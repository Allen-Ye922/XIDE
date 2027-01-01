;;; xide-provider.el --- Model providers, auth, streaming and usage  -*- lexical-binding: t; -*-

;;; Commentary:
;; Two wire protocols cover most vendors:
;;   - `anthropic' : Anthropic Messages API (SSE streaming, tool use)
;;   - `openai'    : OpenAI-compatible /chat/completions (OpenAI, Gemini,
;;                   DeepSeek, OpenRouter, Moonshot/Kimi, Qwen, GLM, Ollama...)
;;
;; All HTTP goes through an asynchronous curl process.  Headers (which
;; contain the API key) are passed through stdin with `curl -K -', so the
;; key never shows up in `ps'; the request body goes through a 0600 temp
;; file.  Nothing ever blocks Emacs.
;;
;; Credentials: `xide-login' asks for the key once and stores it with
;; auth-source (~/.authinfo.gpg or whatever `auth-sources' says).  After
;; that keys are picked up automatically.  Environment variables work too.

;;; Code:

(require 'xide-core)

;; loaded with the first key that is looked up: Claude Code needs none
(autoload 'auth-source-search "auth-source")
(autoload 'auth-source-forget+ "auth-source")
(defvar auth-sources)
(defvar auth-source-save-behavior)
(defvar auth-source-ignore-non-existing-file) ; new in Emacs 31

;;;; Provider table

(defcustom xide-providers
  '((claude-code :name "Claude Code" :protocol claude-code
                 ;; models come from `xide-claude-model-families'
                 :families t)
    (anthropic :name "Anthropic API" :protocol anthropic
               :url "https://api.anthropic.com" :env "ANTHROPIC_API_KEY"
               :login-url "https://console.anthropic.com/settings/keys"
               :key-regexp "sk-ant-[A-Za-z0-9_-]\\{20,\\}"
               :models ("claude-opus-5-6" "claude-opus-5-5" "claude-sonnet-5-6"
                        "claude-sonnet-5-5" "claude-haiku-5-5" "claude-fable-5-2"))
    (openai :name "OpenAI" :protocol openai
            :url "https://api.openai.com/v1" :env "OPENAI_API_KEY"
            :login-url "https://platform.openai.com/api-keys"
            :key-regexp "sk-\\(?:proj-\\|svcacct-\\)?[A-Za-z0-9_-]\\{20,\\}"
            :models ("gpt-5" "gpt-5-mini"))
    (gemini :name "Google Gemini" :protocol openai
            :url "https://generativelanguage.googleapis.com/v1beta/openai"
            :env "GEMINI_API_KEY"
            :login-url "https://aistudio.google.com/app/apikey"
            :key-regexp "AIza[0-9A-Za-z_-]\\{35\\}"
            :models ("gemini-2.5-pro" "gemini-2.5-flash"))
    (deepseek :name "DeepSeek" :protocol openai
              :url "https://api.deepseek.com" :env "DEEPSEEK_API_KEY"
              :login-url "https://platform.deepseek.com/api_keys"
              :key-regexp "sk-[0-9a-f]\\{32\\}"
              :balance deepseek
              :models ("deepseek-chat" "deepseek-reasoner"))
    (openrouter :name "OpenRouter" :protocol openai
                :url "https://openrouter.ai/api/v1" :env "OPENROUTER_API_KEY"
                :oauth openrouter
                :login-url "https://openrouter.ai/settings/keys"
                :key-regexp "sk-or-v1-[0-9a-f]\\{64\\}"
                :balance openrouter
                :models ("anthropic/claude-sonnet-5.6" "openai/gpt-5"))
    (moonshot :name "Moonshot/Kimi" :protocol openai
              :url "https://api.moonshot.cn/v1" :env "MOONSHOT_API_KEY"
              :login-url "https://platform.moonshot.cn/console/api-keys"
              :key-regexp "sk-[A-Za-z0-9]\\{32,64\\}"
              :balance moonshot
              :models ("kimi-k2-turbo-preview"))
    (qwen :name "Qwen (Alibaba)" :protocol openai
          :url "https://dashscope.aliyuncs.com/compatible-mode/v1"
          :env "DASHSCOPE_API_KEY"
          :login-url "https://bailian.console.aliyun.com/?tab=model#/api-key"
          :key-regexp "sk-[0-9a-f]\\{32\\}"
          :models ("qwen-max" "qwen-plus"))
    (zhipu :name "Zhipu GLM" :protocol openai
           :url "https://open.bigmodel.cn/api/paas/v4" :env "ZHIPU_API_KEY"
           :login-url "https://open.bigmodel.cn/usercenter/proj-mgmt/apikeys"
           :key-regexp "[0-9a-f]\\{32\\}\\.[A-Za-z0-9]\\{16\\}"
           :models ("glm-4.6"))
    (ollama :name "Ollama (local)" :protocol openai
            :url "http://localhost:11434/v1" :no-auth t
            :models ("qwen3-coder" "llama3.3")))
  "Providers XIDE can talk to.
Each entry is (ID . PLIST).  Keys:
  :name      display name
  :protocol  `claude-code' (your Claude subscription, through the Claude
             Code CLI), `anthropic' or `openai' (API keys)
  :url       API base URL (openai protocol: the part before /chat/completions)
  :env       environment variable holding the key (fallback)
  :host      auth-source host (defaults to the URL host)
  :no-auth   non-nil when no key is needed
  :balance   remote balance endpoint kind: `openrouter', `deepseek', `moonshot'
  :login-url page where you sign in and create an API key
  :key-regexp what a key looks like, to pick it up from the clipboard
  :oauth     `openrouter': sign in through OAuth (PKCE); the key comes back
             to Emacs on its own
  :oauth-url / :oauth-exchange  override the OAuth endpoints
  :models    model ids offered by default (fetch more with `xide-fetch-models')"
  :group 'xide
  :type '(alist :key-type symbol :value-type plist))

(defcustom xide-model-prices
  '(("claude-fable-5-2" 8.0 40.0) ("claude-fable-5-1" 10.0 50.0)
    ("claude-opus-5-6" 4.0 20.0) ("claude-opus-5-5" 4.0 20.0)
    ("claude-opus-5" 5.0 25.0) ("claude-opus-4-8" 5.0 25.0)
    ("claude-sonnet-5-6" 2.0 10.0) ("claude-sonnet-5-5" 2.0 10.0)
    ("claude-sonnet-5" 2.0 10.0) ("claude-sonnet-4-6" 3.0 15.0)
    ("claude-haiku-5-5" 0.10 0.50) ("claude-haiku-4-5" 1.0 5.0))
  "USD per million (input output) tokens, keyed by model id.
Models not listed are tracked in tokens only.  Add your own."
  :group 'xide
  :type '(repeat (list string number number)))

(defcustom xide-provider-budgets nil
  "Alist (PROVIDER-ID . MONTHLY-USD) shown as a usage bar in the models panel."
  :group 'xide
  :type '(alist :key-type symbol :value-type number))

(defcustom xide-max-output-tokens 32000
  "max_tokens for Anthropic requests (streaming, so large values are fine)."
  :group 'xide
  :type 'integer)

(defcustom xide-anthropic-effort nil
  "Optional `output_config.effort' for Anthropic: nil, \"low\" ... \"max\"."
  :group 'xide
  :type '(choice (const nil) string))

(defcustom xide-anthropic-server-fallbacks t
  "When non-nil, ask Anthropic to fall back to another model on a refusal.
Applies to models in `xide-anthropic-fallback-models' and uses the
`server-side-fallback-2026-07-01' beta with `fallbacks: \"default\"'."
  :group 'xide
  :type 'boolean)

(defcustom xide-anthropic-fallback-models
  '("claude-fable-5-2" "claude-fable-5-1" "claude-opus-5-6" "claude-opus-5-5"
    "claude-opus-5" "claude-sonnet-5-6" "claude-sonnet-5-5")
  "Models for which server-side refusal fallbacks are requested."
  :group 'xide
  :type '(repeat string))

(defcustom xide-curl-program "curl"
  "The curl executable."
  :group 'xide
  :type 'string)

(defun xide-provider (id)
  "Plist of provider ID."
  (alist-get id xide-providers))

(defun xide-provider-get (id key)
  "Property KEY of provider ID."
  (plist-get (xide-provider id) key))

(defun xide-provider-name (id)
  "Display name of provider ID."
  (or (xide-provider-get id :name) (symbol-name id)))

(defun xide-url-parts (url)
  "Scheme, host and port of URL: a list of strings, or nil.
The port is nil when URL names none.  (`url-generic-parse-url' would
load ten times what this takes.)"
  (let ((case-fold-search t))
    (and url (string-match "\\`\\([a-z][-+.a-z0-9]*\\)://\\(?:[^@/?#]+@\\)?\\(\\[[^]/?#]+\\]\\|[^:/?#]*\\)\\(?::\\([0-9]+\\)\\)?" url)
         (list (downcase (match-string 1 url)) (downcase (match-string 2 url)) (match-string 3 url)))))

(defun xide-provider-host (id)
  "auth-source host for provider ID."
  (or (xide-provider-get id :host) (nth 1 (xide-url-parts (xide-provider-get id :url)))))

(defconst xide-effort-levels '(low medium high xhigh max)
  "All effort levels, weakest first.")

(defcustom xide-claude-model-families
  '(("default" "your plan's default model, chosen by Claude Code")
    ("fable" "Fable - most capable; on Pro it needs extra usage credits"
     ("claude-fable-5-2" "Fable 5.2")
     ("claude-fable-5-1" "Fable 5.1")
     ("claude-fable-5" "Fable 5"))
    ("opus" "Opus - strong all-rounder"
     ("claude-opus-5-6" "Opus 5.6")
     ("claude-opus-5-5" "Opus 5.5")
     ("claude-opus-5" "Opus 5")
     ("claude-opus-4-8" "Opus 4.8")
     ("claude-opus-4-7" "Opus 4.7")
     ("claude-opus-4-6" "Opus 4.6" (low medium high max))
     ("claude-opus-4-5" "Opus 4.5" (low medium high)))
    ("sonnet" "Sonnet - fast everyday coding"
     ("claude-sonnet-5-6" "Sonnet 5.6")
     ("claude-sonnet-5-5" "Sonnet 5.5")
     ("claude-sonnet-5" "Sonnet 5")
     ("claude-sonnet-4-6" "Sonnet 4.6" (low medium high max)))
    ("haiku" "Haiku - fastest, lightest on quota"
     ("claude-haiku-5-5" "Haiku 5.5")
     ("claude-haiku-4-5" "Haiku 4.5" none))
    ("opusplan" "Opus while planning, Sonnet while editing"))
  "Claude model families: (ALIAS DESCRIPTION VERSION...).
ALIAS always means the newest version of the family.  Each VERSION is
(MODEL-ID LABEL [EFFORTS]); EFFORTS lists the effort levels the model
accepts, `none' when it has no effort setting, and all levels if omitted.
Versions are listed newest first.  Retired versions are left out:
Claude Code rejects some and silently runs the newest model for others."
  :group 'xide
  :type '(repeat sexp))

(defcustom xide-model-descriptions nil
  "One-line descriptions of other providers' models, shown in pickers."
  :group 'xide
  :type '(alist :key-type string :value-type string))

(defun xide-model-family (model)
  "Family entry of `xide-claude-model-families' that MODEL is or belongs to."
  (seq-find (lambda (f) (or (equal (car f) model) (assoc model (cddr f))))
            xide-claude-model-families))

(defun xide-model-version (model)
  "(MODEL-ID LABEL [EFFORTS]) when MODEL is a known Claude version."
  (assoc model (cddr (xide-model-family model))))

(defun xide-model-label (model)
  "Readable name of MODEL: \"Sonnet 4.5\" for a version, the name itself otherwise."
  (or (nth 1 (xide-model-version model)) model))

(defun xide-model-description (model)
  "One-line description of MODEL for pickers."
  (let ((f (xide-model-family model)))
    (cond ((and f (equal (car f) model)) (nth 1 f))
          (f (nth 1 (xide-model-version model)))
          (t (cdr (assoc model xide-model-descriptions))))))

(defun xide-model-efforts (model)
  "Effort levels MODEL accepts (nil if it has no effort setting)."
  (let ((e (nth 2 (xide-model-version model))))
    (cond ((eq e 'none) nil)
          (e e)
          (t xide-effort-levels))))

(defun xide-effort-for-model (effort model)
  "EFFORT as MODEL can take it: the strongest allowed level not above it."
  (when effort
    (let ((allowed (xide-model-efforts model)))
      (if (memq effort allowed) effort
        (car (last (seq-filter (lambda (l) (<= (seq-position xide-effort-levels l)
                                               (seq-position xide-effort-levels effort)))
                               allowed)))))))

(defun xide-provider-pinned-models (id)
  "Models of provider ID listed in the LINK panel (the full list is in the picker)."
  (if (xide-provider-get id :families)
      (mapcar #'car xide-claude-model-families)
    (xide-provider-models id)))

(defvar xide--fetched-models (make-hash-table :test #'eq)
  "Provider id -> list of model ids fetched from the provider.")

(defun xide-provider-models (id)
  "Model ids for provider ID (configured + fetched)."
  (delete-dups (append (if (xide-provider-get id :families)
                           (mapcan (lambda (f) (cons (car f) (mapcar #'car (cddr f))))
                                   (copy-tree xide-claude-model-families))
                         (xide-provider-get id :models))
                       (gethash id xide--fetched-models))))

;;;; Credentials

(defvar xide--key-cache (make-hash-table :test #'eq)
  "Provider id -> key, so auth-source (and GPG) is hit once per session.")

(defun xide--stored-key (host)
  "The key that auth-source has for HOST, or nil."
  (when-let* ((found (car (auth-source-search :host host :user "xide" :max 1))))
    (let ((s (plist-get found :secret)))
      (if (functionp s) (funcall s) s))))

(defun xide-provider-key (id)
  "API key for provider ID, or nil when not logged in."
  (or (gethash id xide--key-cache)
      (let ((key
             (or (xide--stored-key (xide-provider-host id))
                 (let ((env (xide-provider-get id :env)))
                   (and env (getenv env) (not (string-empty-p (getenv env)))
                        (getenv env))))))
        (when key (puthash id key xide--key-cache))
        key)))

(declare-function xide-cc-ready-p "xide-claude-code")
(declare-function xide-cc-login "xide-claude-code")

(defun xide-provider-ready-p (id)
  "Non-nil when provider ID can be used."
  (if (eq (xide-provider-get id :protocol) 'claude-code)
      (and (fboundp 'xide-cc-ready-p) (xide-cc-ready-p))
    (or (xide-provider-get id :no-auth) (xide-provider-key id))))

(defun xide-read-provider (&optional prompt only-ready current named)
  "Read a provider id with PROMPT.  With ONLY-READY, offer logged-in ones.
CURRENT comes first, so RET keeps it.  NAMED as for `xide-read-choice'."
  (let* ((ids (mapcar #'car xide-providers))
         (ids (if only-ready (seq-filter #'xide-provider-ready-p ids) ids)))
    (unless ids (user-error "No provider linked yet - run M-x xide-login"))
    (when (memq current ids) (setq ids (cons current (remq current ids))))
    (xide-read-choice (or prompt "Provider")
                      (mapcar (lambda (id)
                                (cons (xide-provider-name id)
                                      (cons id (if (xide-provider-ready-p id) '("linked" "●") '("offline" "○")))))
                              ids)
                      named)))

;;;###autoload
(defun xide--replace-stored-key (host key)
  "Put KEY in the place of the one an earlier login saved for HOST.
`auth-source-search' gives an entry that exists as it is, and saves
nothing then.  Return non-nil when there was one."
  (require 'auth-source)
  (let ((rx (concat "^machine[ \t]+" (regexp-quote host) "[ \t]+login[ \t]+xide[ \t]+"
                    "\\(?:port[ \t]+[^ \t\n]+[ \t]+\\)?password[ \t]+\\([^ \t\n]+\\)")))
    (seq-some
     (lambda (source)
       (let ((file (if (consp source) (plist-get source :source) source))
             (coding-system-for-read 'utf-8-unix) (coding-system-for-write 'utf-8-unix))
         (when (and (stringp file) (file-exists-p file))
           (with-temp-buffer
             (insert-file-contents file)
             (when (re-search-forward rx nil t)
               (replace-match key t t nil 1)
               (xide--no-lock (write-region nil nil file nil 'silent))
               t)))))
     auth-sources)))

(defun xide--save-key (host key)
  "Save KEY for HOST in auth-source.  Return non-nil when it is there."
  (unless (xide--replace-stored-key host key)
    (let* ((auth-source-save-behavior t)
           ;; the first key makes the file
           (auth-source-ignore-non-existing-file nil)
           (created (car (auth-source-search :host host :user "xide" :port "https"
                                             :secret key :create t :max 1)))
           (save (plist-get created :save-function)))
      (when (functionp save) (funcall save))))
  (auth-source-forget+ :host host :user "xide")
  (equal (xide--stored-key host) key))

(defun xide--store-key (provider key)
  "Save KEY for PROVIDER in auth-source, then verify it."
  (let* ((host (xide-provider-host provider))
         (failed (condition-case err (if (xide--save-key host key) nil "")
                   (error (concat ": " (error-message-string err))))))
    (when failed
      (display-warning
       'xide (format "%s is linked until Emacs closes: its key could not be saved in `auth-sources'%s"
                     (xide-provider-name provider) failed))))
  (puthash provider key xide--key-cache)
  (message "XIDE: %s linked, verifying..." (xide-provider-name provider))
  (xide-fetch-models provider t)
  (xide-refresh-balance provider)
  (xide-invalidate 'models))

(defun xide--return-to-emacs ()
  "Bring the Emacs frame back to the front after a browser sign-in."
  (let ((f (selected-frame)))
    (when (display-graphic-p f)
      (ignore-errors (make-frame-visible f))
      (ignore-errors (select-frame-set-input-focus f)))))

(defun xide--clipboard ()
  "Current clipboard text, or nil."
  (and (display-graphic-p)
       (ignore-errors (let ((s (gui-get-selection 'CLIPBOARD 'STRING)))
                        (and (stringp s) (substring-no-properties s))))))

(defun xide--read-key (provider)
  "Read PROVIDER's key: typed or pasted, or picked up as soon as it is copied."
  (let* ((rx (xide-provider-get provider :key-regexp))
         (before (xide--clipboard))
         (timer nil))
    (unwind-protect
        (catch 'xide--key
          (when rx
            (setq timer
                  (run-with-timer
                   0.4 0.4
                   (lambda ()
                     (let ((c (xide--clipboard)))
                       (when (and c (not (equal c before))
                                  (string-match (concat "\\`[ \t\n]*\\(" rx "\\)[ \t\n]*\\'") c))
                         (throw 'xide--key (match-string 1 c))))))))
          (read-passwd (format "%s API key (paste, or just copy it in the browser): "
                               (xide-provider-name provider))))
      (when timer (cancel-timer timer)))))

;;;###autoload
(cl-defun xide-login (provider)
  "Link PROVIDER: open its sign-in page, come back with the key.
Claude Code (your Claude subscription) signs in with `claude auth login'.
OpenRouter signs in through OAuth and returns the key to Emacs by
itself.  For the others, the browser opens their API-key page: create a
key and copy it - XIDE notices the copied key, stores it in auth-source
and brings Emacs back (you can also paste it).  Later sessions log in
automatically."
  (interactive (list (xide-read-provider "Link provider")))
  (when (eq (xide-provider-get provider :protocol) 'claude-code)
    (xide-cc-login)
    (cl-return-from xide-login nil))
  (when (xide-provider-get provider :no-auth)
    (user-error "%s needs no key" (xide-provider-name provider)))
  (if (eq (xide-provider-get provider :oauth) 'openrouter)
      (xide--login-openrouter provider)
    (when-let* ((url (xide-provider-get provider :login-url)))
      (browse-url url)
      (message "Opened %s - sign in, create an API key and copy it" url))
    (let ((key (string-trim (xide--read-key provider))))
      (when (string-empty-p key) (user-error "Empty key"))
      (xide--return-to-emacs)
      (xide--store-key provider key))))

;;;; OAuth (OpenRouter, PKCE)

(defvar xide--oauth-server nil "Local callback server of a sign-in in progress.")
(defvar xide--oauth-timer nil)

(defun xide--oauth-stop ()
  (when (timerp xide--oauth-timer) (cancel-timer xide--oauth-timer))
  (when (process-live-p xide--oauth-server) (delete-process xide--oauth-server))
  (setq xide--oauth-server nil xide--oauth-timer nil))

(defun xide--pkce-verifier ()
  (substring (secure-hash 'sha256 (format "%s%s%s%s" (random t) (float-time) (emacs-pid)
                                          (secure-hash 'sha256 (format "%s" (random t)))))
             0 64))

(defun xide--pkce-challenge (verifier)
  (base64url-encode-string (secure-hash 'sha256 verifier nil nil t) t))

(defconst xide--oauth-page
  "<!doctype html><meta charset=utf-8><title>XIDE</title>
<body style=\"background:#161b26;color:#aab3c5;font:16px monospace;display:grid;place-items:center;height:90vh\">
<div><h2 style=\"color:#7db4c2\">%s</h2><p>%s</p></div>
<script>setTimeout(function(){window.close()},1500)</script>")

(defun xide--oauth-reply (proc ok text)
  (let ((html (format xide--oauth-page (if ok "✓ XIDE linked" "✗ XIDE sign-in failed") text)))
    (process-send-string
     proc (format "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                  (string-bytes html) html))
    (run-at-time 0.3 nil (lambda () (when (process-live-p proc) (delete-process proc))))))

(defun xide--login-openrouter (provider)
  "Sign in to OpenRouter in the browser; the API key comes back by itself."
  (xide--oauth-stop)
  (let* ((verifier (xide--pkce-verifier))
         (buf "")
         (server
          (make-network-process
           :name "xide-oauth" :server t :host 'local :service t :family 'ipv4 :noquery t
           :filter
           (lambda (proc chunk)
             (setq buf (concat buf chunk))
             (when (string-match "\\`GET \\([^ ]+\\) HTTP" buf)
               (let* ((path (match-string 1 buf))
                      (query (url-parse-query-string (or (cadr (split-string path "?")) "")))
                      (code (cadr (assoc "code" query))))
                 (setq buf "")
                 (cond
                  ((not (string-prefix-p "/callback" path))
                   (xide--oauth-reply proc nil "Unknown page."))
                  ((null code)
                   (xide--oauth-reply proc nil "No authorization code - try C-c a l again.")
                   (xide--oauth-stop))
                  (t
                   (xide--oauth-reply proc t "You can close this tab and go back to Emacs.")
                   (xide--oauth-stop)
                   (xide--return-to-emacs)
                   (message "XIDE: signed in to %s, fetching key..." (xide-provider-name provider))
                   (xide-http-json
                    :url (or (xide-provider-get provider :oauth-exchange)
                             "https://openrouter.ai/api/v1/auth/keys")
                    :method "POST" :headers '("Content-Type: application/json")
                    :body (xide-json-encode `((code . ,code) (code_verifier . ,verifier)
                                              (code_challenge_method . "S256")))
                    :callback
                    (lambda (json err)
                      (let ((key (and json (alist-get 'key json))))
                        (if (and (stringp key) (not err))
                            (xide--store-key provider key)
                          (message "XIDE: %s sign-in failed: %s"
                                   (xide-provider-name provider) (or err "no key returned"))))))))))))))
    (setq xide--oauth-server server
          xide--oauth-timer (run-at-time 600 nil #'xide--oauth-stop))
    (let ((url (concat (or (xide-provider-get provider :oauth-url) "https://openrouter.ai/auth")
                       "?callback_url=" (url-hexify-string
                                         (format "http://localhost:%d/callback"
                                                 (process-contact server :service)))
                       "&code_challenge=" (xide--pkce-challenge verifier)
                       "&code_challenge_method=S256")))
      (browse-url url)
      (message "XIDE: finish signing in to %s in your browser - Emacs comes back when done"
               (xide-provider-name provider))
      url)))

;;;###autoload
(defun xide-logout (provider)
  "Forget the cached key for PROVIDER (the auth-source entry is kept)."
  (interactive (list (xide-read-provider "Unlink" t nil t)))
  (remhash provider xide--key-cache)
  (auth-source-forget+ :host (xide-provider-host provider) :user "xide")
  (xide-invalidate 'models))

;;;; Async HTTP via curl

(defun xide--curl-quote (s)
  "Quote S for a curl config file."
  (concat "\"" (replace-regexp-in-string "[\"\\\\]" "\\\\\\&" s) "\""))

(cl-defun xide-http (&key url (method "POST") headers body on-line on-done)
  "Start an async HTTP request.  Return the process.
HEADERS is a list of \"Name: value\" strings.  BODY is a string or nil.
ON-LINE is called with each complete line of the response as it streams.
ON-DONE is called with (HTTP-STATUS ERROR-STRING) when the process ends."
  (let* ((body-file (when body
                      (let ((f (make-temp-file "xide-body-")))
                        (set-file-modes f #o600)
                        (let ((coding-system-for-write 'utf-8-unix))
                          (write-region body nil f nil 'silent))
                        f)))
         (config (concat
                  "url = " (xide--curl-quote url) "\n"
                  "request = " (xide--curl-quote method) "\n"
                  (mapconcat (lambda (h) (concat "header = " (xide--curl-quote h) "\n"))
                             headers "")
                  (when body-file
                    (concat "data-binary = " (xide--curl-quote (concat "@" body-file)) "\n"))))
         (pending "")
         (status nil)
         (proc
          (make-process
           :name "xide-http"
           :buffer nil
           :command (list xide-curl-program "-sS" "-N" "--no-buffer"
                          "--connect-timeout" "15"
                          "-w" "\n__XIDE_STATUS__:%{http_code}\n" "-K" "-")
           :coding 'utf-8-unix
           :connection-type 'pipe
           :noquery t
           :filter
           (lambda (p chunk)
             ;; when data last came (see `xide-net-stall-seconds')
             (process-put p :xide-last (float-time))
             (setq pending (concat pending chunk))
             (let ((start 0) idx)
               (while (setq idx (string-search "\n" pending start))
                 (let ((line (substring pending start idx)))
                   (setq start (1+ idx))
                   (if (string-prefix-p "__XIDE_STATUS__:" line)
                       (setq status (string-to-number (substring line 16)))
                     (when on-line
                       (condition-case err (funcall on-line line)
                         (error (message "XIDE stream handler error: %S" err)))))))
               (setq pending (substring pending start))))
           :sentinel
           (lambda (p _event)
             (unless (process-live-p p)
               (when body-file (ignore-errors (delete-file body-file)))
               (let ((err (unless (eq (process-exit-status p) 0)
                            (if (eq (process-status p) 'signal) "cancelled"
                              (format "curl exit %d" (process-exit-status p))))))
                 (when (and on-line (not (string-empty-p pending)))
                   (ignore-errors (funcall on-line pending)))
                 (when on-done (funcall on-done status err))))))))
    ;; it waits on the network: its silence may be a dead connection
    (process-put proc :xide-net t)
    (process-put proc :xide-last (float-time))
    (process-send-string proc config)
    (process-send-eof proc)
    proc))

(cl-defun xide-http-json (&key url (method "GET") headers body callback)
  "Request URL and call CALLBACK with (JSON-OR-NIL ERROR)."
  (let ((chunks nil))
    (xide-http :url url :method method :headers headers :body body
               :on-line (lambda (l) (push l chunks))
               :on-done
               (lambda (status err)
                 (let* ((text (string-join (nreverse chunks) "\n"))
                        (json (ignore-errors (xide-json-decode text))))
                   (funcall callback json
                            (or err
                                (and status (>= status 400)
                                     (format "HTTP %s: %s" status
                                             (xide-truncate text 300)))
                                (and (null json) "unparseable response"))))))))

(defun xide-provider-auth-headers (id)
  "HTTP auth headers for provider ID."
  (let ((key (xide-provider-key id)))
    (pcase (xide-provider-get id :protocol)
      ('anthropic (list (concat "x-api-key: " (or key ""))
                        "anthropic-version: 2023-06-01"))
      (_ (and key (list (concat "Authorization: Bearer " key)))))))

;;;; Model list and balance

(defun xide-fetch-models (provider &optional quiet)
  "Fetch the model list of PROVIDER from its /models endpoint."
  (interactive (list (xide-read-provider "Fetch models of" t)))
  (unless (eq (xide-provider-get provider :protocol) 'claude-code)
  (let* ((proto (xide-provider-get provider :protocol))
         (url (concat (xide-provider-get provider :url)
                      (if (eq proto 'anthropic) "/v1/models?limit=100" "/models"))))
    (xide-http-json
     :url url :headers (xide-provider-auth-headers provider)
     :callback
     (lambda (json err)
       (if err
           (progn (xide--set-provider-state provider :error err)
                  (unless quiet (message "XIDE: %s model list failed: %s"
                                         (xide-provider-name provider) err)))
         (let ((ids (delq nil (mapcar (lambda (m) (alist-get 'id m))
                                      (alist-get 'data json)))))
           (puthash provider (sort ids #'string<) xide--fetched-models)
           (xide--set-provider-state provider :error nil :verified t)
           (message "XIDE: %s ✓ %d models" (xide-provider-name provider) (length ids))))
       (xide-invalidate 'models))))))

(defvar xide--provider-state (make-hash-table :test #'eq)
  "Provider id -> plist of :balance :limit :currency :error :verified :checked.")

(defun xide--set-provider-state (id &rest kv)
  "Update state plist of provider ID with KV."
  (let ((pl (gethash id xide--provider-state)))
    (while kv (setq pl (plist-put pl (pop kv) (pop kv))))
    (puthash id pl xide--provider-state)))

(defun xide-provider-state (id)
  "State plist of provider ID."
  (gethash id xide--provider-state))

(defun xide-refresh-balance (provider)
  "Query the remote balance / quota of PROVIDER when it exposes one."
  (let* ((kind (xide-provider-get provider :balance))
         (url (pcase kind
                ('openrouter "https://openrouter.ai/api/v1/key")
                ('deepseek "https://api.deepseek.com/user/balance")
                ('moonshot "https://api.moonshot.cn/v1/users/me/balance"))))
    (when (and url (xide-provider-key provider))
      (xide-http-json
       :url url :headers (xide-provider-auth-headers provider)
       :callback
       (lambda (json err)
         (if err
             (xide--set-provider-state provider :balance-error err)
           (pcase kind
             ('openrouter
              (let ((d (alist-get 'data json)))
                (xide--set-provider-state
                 provider :used (alist-get 'usage d) :limit (alist-get 'limit d)
                 :currency "$" :balance-error nil)))
             ('deepseek
              (let ((info (xide-alist-path json 'balance_infos 0)))
                (xide--set-provider-state
                 provider :balance (string-to-number (or (alist-get 'total_balance info) "0"))
                 :currency (if (equal (alist-get 'currency info) "CNY") "¥" "$")
                 :balance-error nil)))
             ('moonshot
              (xide--set-provider-state
               provider :balance (xide-alist-path json 'data 'available_balance)
               :currency "¥" :balance-error nil))))
         (xide--set-provider-state provider :checked (float-time))
         (xide-invalidate 'models))))))

(defun xide-refresh-all-balances ()
  "Refresh remote balances of every logged-in provider."
  (interactive)
  (dolist (cell xide-providers)
    (when (xide-provider-key (car cell))
      (xide-refresh-balance (car cell)))))

;;;; Usage accounting (local, persistent)

(defvar xide--usage nil
  "Usage records: list of ((PROVIDER MODEL DATE) . [IN OUT CACHE COST REQS]).")
(defvar xide--usage-loaded nil)
(defvar xide--usage-save-timer nil)

(defun xide--usage-file () (xide-data-file "usage.eld"))

(defun xide-usage-load ()
  "Load usage statistics from disk once."
  (unless xide--usage-loaded
    (setq xide--usage (xide-read-sexp (xide--usage-file))
          xide--usage-loaded t)))

(defvar xide--usage-unsaved nil
  "Usage this Emacs recorded since its last save: alist like `xide--usage'.")

(defun xide--usage-add (alist key v)
  "Add vector V into the entry KEY of ALIST; return the (possibly new) ALIST."
  (let ((cell (assoc key alist)))
    (unless cell
      (setq cell (cons key (vector 0 0 0 0.0 0)))
      (push cell alist))
    (dotimes (i 5) (aset (cdr cell) i (+ (aref (cdr cell) i) (aref v i))))
    alist))

(defun xide--usage-save ()
  "Merge this Emacs's new usage into the shared file.
Several XIDEs (one per project) may run at once: each re-reads the file
and adds only what it recorded itself, so no one's counts are lost."
  (setq xide--usage-save-timer nil)
  (when xide--usage-unsaved
    (let ((disk (xide-read-sexp (xide--usage-file))))
      (dolist (cell xide--usage-unsaved)
        (setq disk (xide--usage-add disk (car cell) (cdr cell))))
      (xide-write-sexp (xide--usage-file) disk)
      (setq xide--usage disk xide--usage-unsaved nil))))

(defun xide-model-price (model)
  "Return (IN OUT) USD per Mtok for MODEL or nil."
  (or (cdr (assoc model xide-model-prices))
      ;; OpenRouter style "vendor/model", versions written with dots
      (let ((name (car (last (split-string model "/")))))
        (or (cdr (assoc name xide-model-prices))
            (cdr (assoc (subst-char-in-string ?. ?- name) xide-model-prices))))))

(defun xide-usage-record (provider model in out &optional cache-read cache-write)
  "Account IN/OUT tokens (and cache reads/writes) for PROVIDER MODEL.
Return the cost in USD (or nil when the price is unknown)."
  (xide-usage-load)
  (let* ((date (format-time-string "%Y-%m-%d"))
         (key (list provider model date))
         (cell (or (assoc key xide--usage)
                   (car (push (cons key (vector 0 0 0 0.0 0)) xide--usage))))
         (v (cdr cell))
         (price (xide-model-price model))
         (cr (or cache-read 0)) (cw (or cache-write 0))
         (cost (when price
                 (/ (+ (* (or in 0) (nth 0 price))
                       (* cr (nth 0 price) 0.1)
                       (* cw (nth 0 price) 1.25)
                       (* (or out 0) (nth 1 price)))
                    1e6))))
    (aset v 0 (+ (aref v 0) (or in 0) cw))
    (aset v 1 (+ (aref v 1) (or out 0)))
    (aset v 2 (+ (aref v 2) cr))
    (aset v 3 (+ (aref v 3) (or cost 0.0)))
    (aset v 4 (1+ (aref v 4)))
    (setq xide--usage-unsaved
          (xide--usage-add xide--usage-unsaved key
                           (vector (+ (or in 0) cw) (or out 0) cr (or cost 0.0) 1)))
    (unless xide--usage-save-timer
      (setq xide--usage-save-timer (run-with-idle-timer 5 nil #'xide--usage-save)))
    (xide-invalidate 'models)
    cost))

(defun xide-usage-sum (pred)
  "Sum usage vectors whose key (PROVIDER MODEL DATE) satisfies PRED."
  (xide-usage-load)
  (let ((acc (vector 0 0 0 0.0 0)))
    (dolist (cell xide--usage acc)
      (when (funcall pred (car cell))
        (dotimes (i 5) (aset acc i (+ (aref acc i) (aref (cdr cell) i))))))))

;;;; Protocol adapters
;;
;; Neutral message format (what agents store):
;;   (:role user :text STR)
;;   (:role assistant :text STR :calls ((:id :name :input) ...)
;;    :raw VECTOR-OF-ANTHROPIC-BLOCKS :provider ID)
;;   (:role tool :results ((:id :name :content STR :error BOOL) ...))
;; Tool specs: list of (NAME DESCRIPTION SCHEMA-ALIST).

(defun xide--paired-messages (messages)
  "MESSAGES with a result for each call, after the message that made it.
Claude Code tells of calls that run side by side one by one, and a turn
cut off leaves some without a result: other providers refuse both."
  (let (out open)
    (dolist (m messages)
      (let ((role (plist-get m :role)))
        (cond
         ((and (eq role 'assistant) open (eq (plist-get (car out) :role) 'assistant))
          (let ((last (car out)))
            (setcar out (list :role 'assistant
                              :text (string-join (seq-remove (lambda (s) (string-empty-p (or s "")))
                                                             (list (plist-get last :text) (plist-get m :text)))
                                                 "\n")
                              :calls (append (plist-get last :calls) (plist-get m :calls))
                              :provider (plist-get m :provider)))))
         ((eq role 'tool)
          (let ((mine (seq-filter (lambda (r) (seq-find (lambda (c) (equal (plist-get c :id) (plist-get r :id)))
                                                        open))
                                  (plist-get m :results))))
            (setq open (seq-remove (lambda (c) (seq-find (lambda (r) (equal (plist-get c :id) (plist-get r :id)))
                                                         mine))
                                   open))
            (when mine (push (list :role 'tool :results mine) out))))
         (t
          (when open (push (xide--no-results open) out) (setq open nil))
          (push m out)))
        (when (eq role 'assistant) (setq open (append open (plist-get m :calls))))))
    (when open (push (xide--no-results open) out))
    (nreverse out)))

(defun xide--no-results (calls)
  "A message that says CALLS came to no result."
  (list :role 'tool :results
        (mapcar (lambda (c) (list :id (plist-get c :id) :name (plist-get c :name) :error t
                                  :content "No result: the turn was interrupted."))
                calls)))

(defun xide--user-text (m)
  "What M, a message of yours, tells the model.
Before what you wrote comes what XIDE has to say: see `xide-undo-news'."
  (if-let* ((news (plist-get m :news))) (concat news "\n\n" (plist-get m :text)) (plist-get m :text)))

(defun xide--anthropic-messages (messages provider)
  "Convert neutral MESSAGES to Anthropic `messages' for PROVIDER."
  (let (out)
    (dolist (m (xide--paired-messages messages))
      (let* ((role (plist-get m :role))
             (wire-role (if (eq role 'assistant) "assistant" "user"))
             (blocks
              (pcase role
                ('user (list `((type . "text") (text . ,(xide--user-text m)))))
                ('assistant
                 (if (and (plist-get m :raw) (eq (plist-get m :provider) provider))
                     (append (plist-get m :raw) nil)
                   (append
                    (unless (string-empty-p (or (plist-get m :text) ""))
                      (list `((type . "text") (text . ,(plist-get m :text)))))
                    (mapcar (lambda (c)
                              `((type . "tool_use") (id . ,(plist-get c :id))
                                (name . ,(plist-get c :name))
                                (input . ,(or (plist-get c :input) (make-hash-table)))))
                            (plist-get m :calls)))))
                ('tool
                 (mapcar (lambda (r)
                           `((type . "tool_result") (tool_use_id . ,(plist-get r :id))
                             (content . ,(plist-get r :content))
                             ,@(when (plist-get r :error) '((is_error . t)))))
                         (plist-get m :results))))))
        (when blocks
          (if (and out (equal (alist-get 'role (car out)) wire-role))
              (setf (alist-get 'content (car out))
                    (vconcat (alist-get 'content (car out)) blocks))
            (push `((role . ,wire-role) (content . ,(vconcat blocks))) out)))))
    (vconcat (nreverse out))))

(defun xide--openai-messages (system messages)
  "Convert SYSTEM and neutral MESSAGES to OpenAI chat messages."
  (let ((out (list `((role . "system") (content . ,system)))))
    (dolist (m (xide--paired-messages messages))
      (pcase (plist-get m :role)
        ('user (push `((role . "user") (content . ,(xide--user-text m))) out))
        ('assistant
         (let ((calls (plist-get m :calls)))
           (push `((role . "assistant")
                   (content . ,(let ((tx (plist-get m :text)))
                                 (if (and tx (not (string-empty-p tx))) tx :null)))
                   ,@(when calls
                       `((tool_calls
                          . ,(vconcat
                              (mapcar (lambda (c)
                                        `((id . ,(plist-get c :id)) (type . "function")
                                          (function (name . ,(plist-get c :name))
                                                    (arguments . ,(xide-json-encode
                                                                   (or (plist-get c :input)
                                                                       (make-hash-table)))))))
                                      calls))))))
                 out)))
        ('tool
         (dolist (r (plist-get m :results))
           (push `((role . "tool") (tool_call_id . ,(plist-get r :id))
                   (content . ,(plist-get r :content)))
                 out)))))
    (vconcat (nreverse out))))

(defun xide--build-request (provider model system messages tools &optional effort)
  "Return (URL HEADERS BODY) for a streaming chat request.
EFFORT (a symbol or string) is sent as Anthropic's output_config.effort."
  (let ((base (xide-provider-get provider :url))
        (headers (append (xide-provider-auth-headers provider)
                         (list "content-type: application/json"
                               "accept: text/event-stream"))))
    (pcase (xide-provider-get provider :protocol)
      ('anthropic
       (let* ((fallback (and xide-anthropic-server-fallbacks
                             (member model xide-anthropic-fallback-models)))
              (body `((model . ,model)
                      (max_tokens . ,xide-max-output-tokens)
                      (stream . t)
                      (system . ,system)
                      (cache_control (type . "ephemeral"))
                      (messages . ,(xide--anthropic-messages messages provider))
                      ,@(when tools
                          `((tools . ,(vconcat
                                       (mapcar (lambda (tl)
                                                 `((name . ,(nth 0 tl))
                                                   (description . ,(nth 1 tl))
                                                   (input_schema . ,(nth 2 tl))))
                                               tools)))))
                      ,@(when-let* ((e (or effort xide-anthropic-effort)))
                          `((output_config (effort . ,(format "%s" e)))))
                      ,@(when fallback '((fallbacks . "default"))))))
         (list (concat base "/v1/messages")
               (if fallback
                   (cons "anthropic-beta: server-side-fallback-2026-07-01" headers)
                 headers)
               (xide-json-encode body))))
      (_
       (let ((body `((model . ,model)
                     (stream . t)
                     (stream_options (include_usage . t))
                     (messages . ,(xide--openai-messages system messages))
                     ,@(when tools
                         `((tools . ,(vconcat
                                      (mapcar (lambda (tl)
                                                `((type . "function")
                                                  (function (name . ,(nth 0 tl))
                                                            (description . ,(nth 1 tl))
                                                            (parameters . ,(nth 2 tl)))))
                                              tools))))))))
         (list (concat base "/chat/completions") headers (xide-json-encode body)))))))

;;;; Stream assemblers

(defun xide--parse-input (s)
  "Parse accumulated tool input JSON string S into an alist."
  (if (or (null s) (string-empty-p (string-trim s))) nil
    (condition-case nil (xide-json-decode s)
      (error (list (cons '_invalid_json s))))))

(defun xide--error-text (obj)
  "What the error in OBJ, a provider's answer, says; nil when there is none.
Most send {\"error\": {\"message\": ...}}, some a string, or all of it in
an array."
  (when (and (vectorp obj) (> (length obj) 0)) (setq obj (aref obj 0)))
  (let* ((get (lambda (o &rest keys)
                (and (consp o) (consp (car o))
                     (seq-some (lambda (k) (let ((v (alist-get k o))) (and (stringp v) (not (string-empty-p v)) v)))
                               keys))))
         (e (and (consp obj) (consp (car obj)) (alist-get 'error obj))))
    (cond ((stringp e) e)
          ((funcall get e 'message 'detail 'msg 'type))
          ((memq e '(nil :false)) (funcall get obj 'message 'detail 'msg 'error_msg))
          (t (format "%S" e)))))

(defun xide--anthropic-assembler (cb)
  "Return (ON-EVENT . FINISH) for an Anthropic SSE stream.
CB is a plist of callbacks :text :thinking :usage."
  (let ((blocks (make-hash-table)) (max-index -1)
        (stop nil) (in 0) (out 0) (cr 0) (cw 0) (err nil) (model nil))
    (cons
     (lambda (ev)
       (pcase (alist-get 'type ev)
         ("message_start"
          (let ((u (xide-alist-path ev 'message 'usage)))
            (setq model (xide-alist-path ev 'message 'model))
            (setq in (or (alist-get 'input_tokens u) 0)
                  cr (or (alist-get 'cache_read_input_tokens u) 0)
                  cw (or (alist-get 'cache_creation_input_tokens u) 0))))
         ("content_block_start"
          (let* ((i (alist-get 'index ev)) (b (alist-get 'content_block ev)))
            (setq max-index (max max-index i))
            (puthash i (list :type (alist-get 'type b) :id (alist-get 'id b)
                             :name (alist-get 'name b)
                             :text (or (alist-get 'text b) (alist-get 'thinking b) "")
                             :json "" :signature (or (alist-get 'signature b) "")
                             :data (alist-get 'data b))
                     blocks)
            (when (equal (alist-get 'type b) "tool_use")
              (funcall (plist-get cb :tool-start) (alist-get 'name b)))))
         ("content_block_delta"
          (let* ((i (alist-get 'index ev)) (d (alist-get 'delta ev))
                 (b (gethash i blocks)))
            (pcase (alist-get 'type d)
              ("text_delta"
               (setq b (plist-put b :text (concat (plist-get b :text) (alist-get 'text d))))
               (funcall (plist-get cb :text) (alist-get 'text d)))
              ("thinking_delta"
               (setq b (plist-put b :text (concat (plist-get b :text) (alist-get 'thinking d))))
               (funcall (plist-get cb :thinking) (alist-get 'thinking d)))
              ("signature_delta"
               (setq b (plist-put b :signature (concat (plist-get b :signature)
                                                       (alist-get 'signature d)))))
              ("input_json_delta"
               (setq b (plist-put b :json (concat (plist-get b :json)
                                                  (alist-get 'partial_json d))))))
            (puthash i b blocks)))
         ("message_delta"
          (when-let* ((r (xide-alist-path ev 'delta 'stop_reason))) (setq stop r))
          (when-let* ((o (xide-alist-path ev 'usage 'output_tokens))) (setq out o)))
         ("error" (setq err (or (xide--error-text ev) "stream error")))))
     (lambda ()
       (let (raw text calls)
         (dotimes (i (1+ max-index))
           (when-let* ((b (gethash i blocks)))
             (pcase (plist-get b :type)
               ("text"
                (setq text (concat text (plist-get b :text)))
                (push `((type . "text") (text . ,(plist-get b :text))) raw))
               ("thinking"
                (push `((type . "thinking") (thinking . ,(plist-get b :text))
                        (signature . ,(plist-get b :signature)))
                      raw))
               ("redacted_thinking"
                (push `((type . "redacted_thinking") (data . ,(plist-get b :data))) raw))
               ("tool_use"
                (let ((input (xide--parse-input (plist-get b :json))))
                  (push (list :id (plist-get b :id) :name (plist-get b :name) :input input)
                        calls)
                  (push `((type . "tool_use") (id . ,(plist-get b :id))
                          (name . ,(plist-get b :name))
                          (input . ,(or input (make-hash-table))))
                        raw))))))
         (list :text (or text "") :calls (nreverse calls) :raw (vconcat (nreverse raw))
               :stop stop :error err :model model
               :usage (list :in in :out out :cache-read cr :cache-write cw)))))))

(defun xide--said (s)
  "S when it is a string that says something, else nil.
Some providers send \"\" for an id that they do not give, or gave before."
  (and (stringp s) (not (string-empty-p s)) s))

(defun xide--openai-assembler (cb)
  "Return (ON-EVENT . FINISH) for an OpenAI-compatible SSE stream."
  (let ((text "") (calls (make-hash-table)) (max-index -1)
        (stop nil) (in 0) (out 0) (cr 0) (err nil))
    (cons
     (lambda (ev)
       (when (alist-get 'error ev) (setq err (xide--error-text ev)))
       (when-let* ((u (alist-get 'usage ev)))
         (setq in (or (alist-get 'prompt_tokens u) in)
               out (or (alist-get 'completion_tokens u) out)
               cr (or (xide-alist-path u 'prompt_tokens_details 'cached_tokens) cr)))
       (when-let* ((choice (xide-alist-path ev 'choices 0)))
         (let ((d (alist-get 'delta choice)))
           (when-let* ((r (alist-get 'finish_reason choice))) (setq stop r))
           (when-let* ((th (or (alist-get 'reasoning_content d) (alist-get 'reasoning d))))
             (when (stringp th) (funcall (plist-get cb :thinking) th)))
           (when-let* ((c (alist-get 'content d)))
             (when (stringp c)
               (setq text (concat text c))
               (funcall (plist-get cb :text) c)))
           (seq-doseq (tc (or (alist-get 'tool_calls d) []))
             (let* ((fn (alist-get 'function tc))
                    (name (xide--said (alist-get 'name fn)))
                    (id (xide--said (alist-get 'id tc)))
                    (index (alist-get 'index tc))
                    (i (or index (max max-index 0)))
                    (cur (gethash i calls)))
               ;; Gemini numbers none of its calls: a name begins the next one
               (when (and cur name (not index)) (setq i (1+ max-index) cur nil))
               (setq max-index (max max-index i))
               (unless cur
                 (setq cur (list :id nil :name nil :json ""))
                 (when name (funcall (plist-get cb :tool-start) name)))
               (when id (setq cur (plist-put cur :id id)))
               (when name (setq cur (plist-put cur :name (concat (plist-get cur :name) name))))
               (when (stringp (alist-get 'arguments fn))
                 (setq cur (plist-put cur :json (concat (plist-get cur :json)
                                                        (alist-get 'arguments fn)))))
               (puthash i cur calls))))))
     (lambda ()
       (let (out-calls)
         (dotimes (i (1+ max-index))
           (when-let* ((c (gethash i calls)))
             (push (list :id (or (plist-get c :id) (format "call_%d_%d" i (random most-positive-fixnum)))
                         :name (plist-get c :name)
                         :input (xide--parse-input (plist-get c :json)))
                   out-calls)))
         (list :text text :calls (nreverse out-calls) :raw nil :stop stop :error err
               :usage (list :in (- in cr) :out out :cache-read cr :cache-write 0)))))))

(defconst xide-curl-network-exits '(5 6 7 16 18 28 35 52 55 56 92 95)
  "Exit codes of curl that mean the network failed: no DNS, no route, no
connection, or a connection cut off or timed out.")

(cl-defun xide-chat-stream (&key provider model system messages tools effort
                                 on-text on-thinking on-tool-start on-done)
  "Stream one model turn.  Return the curl process.
ON-DONE receives the assembled result plist (see the assemblers) with
:error set on failure, and :net too when the network failed."
  (unless (xide-provider-ready-p provider)
    (error "%s is not linked: M-x xide-login" (xide-provider-name provider)))
  (pcase-let* ((`(,url ,headers ,body)
                (xide--build-request provider model system messages tools effort))
               (cbs (list :text (or on-text #'ignore)
                          :thinking (or on-thinking #'ignore)
                          :tool-start (or on-tool-start #'ignore)))
               (asm (if (eq (xide-provider-get provider :protocol) 'anthropic)
                        (xide--anthropic-assembler cbs)
                      (xide--openai-assembler cbs)))
               (raw nil))
    (xide-http
     :url url :headers headers :body body
     :on-line
     (lambda (line)
       (cond
        ((string-prefix-p "data:" line)
         (let ((data (string-trim (substring line 5))))
           (unless (or (string-empty-p data) (equal data "[DONE]"))
             (funcall (car asm) (xide-json-decode data)))))
        ((string-prefix-p "event:" line) nil)
        ((string-prefix-p ":" line) nil)       ; SSE comment / keepalive
        ((string-empty-p line) nil)
        (t (push line raw))))
     :on-done
     (lambda (status err)
       (let* ((result (funcall (cdr asm)))
              ;; the reply came to its end: how the connection closed after
              ;; it is of no interest
              (err (unless (plist-get result :stop) err))
              (bad (and status (>= status 400)))
              (rawtxt (string-join (nreverse raw) "\n")))
         ;; some say what is wrong with status 200, and nothing else
         (when (or err bad
                   (and (string-empty-p (plist-get result :text)) (null (plist-get result :calls))
                        (not (plist-get result :error)) (not (string-empty-p rawtxt))))
           (let ((msg (or (xide--error-text (ignore-errors (xide-json-decode rawtxt)))
                          (plist-get result :error)
                          (and (not (string-empty-p rawtxt)) (xide-truncate rawtxt 400)))))
             (setq result (plist-put result :error
                                     (format "%s%s" (if (and status (> status 0) (or err bad))
                                                        (format "HTTP %s " status) "")
                                             (or msg err "request failed"))))
             (when (and err (string-match "\\`curl exit \\([0-9]+\\)\\'" err)
                        (memq (string-to-number (match-string 1 err)) xide-curl-network-exits))
               (setq result (plist-put result :net t)))))
         (let ((u (plist-get result :usage)))
           (when (or (> (plist-get u :in) 0) (> (plist-get u :out) 0))
             (plist-put result :cost
                        (xide-usage-record provider model (plist-get u :in) (plist-get u :out)
                                           (plist-get u :cache-read)
                                           (plist-get u :cache-write)))))
         (funcall on-done result))))))

(provide 'xide-provider)
;;; xide-provider.el ends here
