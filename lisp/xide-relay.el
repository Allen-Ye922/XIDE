;;; xide-relay.el --- What the phones talk to -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; What answers the phones (see xide-remote.el).  It runs in a small process
;; of its own, this same Emacs in batch mode, because the Emacs you work in
;; cannot answer while it does something else (a merge, a dialog, garbage
;; collection), and a phone that gets no answer takes it for gone.
;;
;;   phone --- Tailscale --- relay (port 8765) --- link --- Emacs
;;
;; The relay keeps the page, the paired devices (their hashes) and the last
;; fleet Emacs sent, so a phone is let in and shown something at any time.
;; What a phone asks for goes on to Emacs, and the answer back; when Emacs
;; takes long, the phones are told that it is busy.  The relay ends with the
;; link, that is with Emacs, and says so to the phones.
;;
;; A page holds one WebSocket, /api/ws, with JSON messages ("t": what it is):
;;
;;   hello      from the phone: its token, the agents and messages it has, and
;;              what it can take (`v': a page from before has none)
;;   welcome    the device, and the version of the page
;;   up         what the phone does not have yet: agents, messages of the
;;              conversation it shows and the reply being written there, that
;;              the map it shows changed; the next one follows its `ack', so
;;              a slow line is never far behind
;;   watch      which conversation or map the page shows now
;;   req, res   a request and its answer
;;   ping, pong, busy, bye
;;
;; The same is there over plain HTTP, for where a WebSocket does not get
;; through: /api/state, /api/events (Server-Sent Events), /api/agent/ID...
;;
;; Relay and Emacs exchange Lisp lists, one to a line; `xide-relay-receive'
;; and `xide-remote--from-relay' take them.  When the relay cannot have its
;; own process, this code runs inside Emacs, and those two call each other.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar xide-relay-write-limit 2
  "Seconds a phone's connection may take to take what is sent to it.
Past it the connection is dropped: a phone that stopped reading (asleep,
out of reach) would otherwise hold up the others until it reads.")

(defvar xide-relay-busy-after 3
  "Seconds Emacs may take to answer before the phones are told it is busy.")

(defvar xide-relay-ping-interval 15
  "Seconds between the heartbeats of the phones that listen over HTTP.
Over a WebSocket the phone asks for a sign of life when it needs one.")

(defconst xide-relay--max-request (* 256 1024) "Bytes a request may have.")

;;;; State

(defvar xide-relay-tell #'ignore
  "Function that tells Emacs something; called with a message, a list.")
(defvar xide-relay--server nil "The listening process.")
(defvar xide-relay--timer nil)
(defvar xide-relay--files (make-hash-table :test #'equal)
  "Path -> (TYPE BODY TAG . PACKED).
TAG names what is in BODY.  PACKED is BODY as gzip packs it, once a phone
asked for it: nil when there is no gzip here, `not-yet' before.")
(defvar xide-relay--page nil "Version of the page.")
(defvar xide-relay--devices nil "Paired devices: plists (:id :name :hash :control).")
(defvar xide-relay--fleet nil
  "The last fleet from Emacs: (TIME REST AGENTS).
REST is (HASH . JSON) of all but the agents, AGENTS a list of (ID HASH . JSON).")
(defvar xide-relay--talks (make-hash-table :test #'equal)
  "Agent id -> its conversation: (TEXT (HASH . JSON)...).
TEXT is the reply it is writing, the others are the messages before.
Of the agents a phone shows, or showed: it is there while Emacs is busy.")
(defvar xide-relay--phones nil "Phones on a WebSocket, once let in.")
(defvar xide-relay--streams nil "Phones listening over HTTP: (PROC . DEVICE).")
(defvar xide-relay--conns nil "Connections that did not say yet what they want: (TIME . PROC).")
(defvar xide-relay--asks (make-hash-table)
  "What Emacs was asked and has not answered: number -> (TIME FUNCTION PROC).
PROC is the connection that waits for it over HTTP, if one does.")
(defvar xide-relay--n 0 "Number of the last question or update.")
(defvar xide-relay--pinged 0 "When Emacs was last asked for a sign of life.")
(defvar xide-relay--beat 0 "When the phones on HTTP last heard a heartbeat.")
(defvar xide-relay--told nil "The phones Emacs was last told of.")
(defvar xide-relay--watched nil "The agents Emacs was last told that phones show.")

(cl-defstruct (xide-relay-phone (:constructor xide-relay-phone--make) (:copier nil))
  "A phone on a WebSocket."
  proc device tab
  v                               ; what its page can take: nil in one from before
  (heard (float-time))            ; its last word
  (agents (make-hash-table :test #'equal)) ; what it has: agent id -> (HASH . JSON),
  order rest                      ; their order, hash of the rest of the fleet
  watch (talk 'none) text         ; the agent it shows, what it has of its messages and
                                  ; of the reply it is writing (nil: who knows)
  map map-moved                   ; the agent whose map it shows, t when that changed
  update brings                   ; number of the update it has not taken yet, and the
                                  ; agent whose messages that brings, if it does
  busy)                           ; non-nil once told that Emacs is busy

(defun xide-relay--hash (s)
  "A short hash of S, of its UTF-8 whatever the locale."
  (substring (secure-hash 'sha1 (xide-relay--utf8 s)) 0 10))

(defun xide-relay--ask (proc fn kind &rest args)
  "Ask Emacs (KIND NUMBER TIME . ARGS); FN is called with its answer.
PROC: the connection that waits for it, over HTTP."
  (let ((n (cl-incf xide-relay--n)) (now (float-time)))
    (puthash n (list now fn proc) xide-relay--asks)
    (funcall xide-relay-tell (cl-list* kind n now args))))

(defun xide-relay--busy ()
  "Seconds Emacs has owed an answer, when that is long; else nil."
  (let ((oldest nil) (now (float-time)))
    (maphash (lambda (_ a) (when (or (null oldest) (< (car a) oldest)) (setq oldest (car a))))
             xide-relay--asks)
    (and oldest (> (- now oldest) xide-relay-busy-after) (- now oldest))))

(defun xide-relay--device (token)
  "The device TOKEN belongs to, or nil."
  (and (stringp token) (> (length token) 20)
       (let ((h (secure-hash 'sha256 token)))
         (seq-find (lambda (d) (equal (plist-get d :hash) h)) xide-relay--devices))))

;;;; Bytes

(defun xide-relay--utf8 (s)
  (if (multibyte-string-p s) (encode-coding-string s 'utf-8-unix) s))

(defun xide-relay-write (proc &rest strings)
  "Send STRINGS to PROC, or drop PROC when it does not take them in time.
Emacs waits until a connection takes all it is sent, and one that stopped
reading never does: `xide-relay-write-limit' ends the wait.
Non-nil when all was sent."
  (and (process-live-p proc)
       (or (condition-case nil
               (with-timeout (xide-relay-write-limit nil)
                 (dolist (s strings) (process-send-string proc s))
                 t)
             (error nil))
           (progn (delete-process proc) nil))))

(defun xide-relay-line (msg)
  "MSG, a list, as a line for the link between relay and Emacs."
  (let ((print-escape-newlines t) (print-length nil) (print-level nil) (print-circle nil)
        (print-escape-nonascii nil) (print-escape-multibyte nil) (float-output-format nil))
    (concat (xide-relay--utf8 (prin1-to-string msg)) "\n")))

(defun xide-relay-lines (proc chunk fn)
  "Call FN with each line that CHUNK completes on PROC, in order.
That holds when FN waits for something and more arrives meanwhile."
  (process-put proc :in (cons chunk (process-get proc :in)))
  (when (string-search "\n" chunk)
    (let ((lines (split-string (apply #'concat (nreverse (process-get proc :in))) "\n")))
      (process-put proc :in (last lines))
      (process-put proc :lines (append (process-get proc :lines) (butlast lines)))
      (while (process-get proc :lines)
        (let ((lines (process-get proc :lines)))
          (process-put proc :lines (cdr lines))
          (condition-case err (funcall fn (car lines))
            (error (message "XIDE remote: %s" (error-message-string err)))))))))

(defun xide-relay-read (line)
  "The message in LINE."
  (car (read-from-string (decode-coding-string line 'utf-8-unix))))

;;;; HTTP

(defun xide-relay--reply (proc code type body &optional headers)
  "Answer PROC with CODE, content TYPE and BODY, then close.
HEADERS say more, and what a phone may keep: by default nothing."
  (when (and (process-live-p proc) (not (process-get proc :answered)))
    (process-put proc :answered t)
    (let ((b (xide-relay--utf8 body)))
      (when (xide-relay-write
             proc (concat (format "HTTP/1.1 %d %s\r\n" code
                                  (pcase code (200 "OK") (304 "Not Modified") (400 "Bad Request")
                                         (401 "Unauthorized") (403 "Forbidden") (404 "Not Found")
                                         (409 "Conflict") (413 "Payload Too Large")
                                         (503 "Service Unavailable") (_ "Error")))
                          ;; (a length would be that of what the phone has)
                          (unless (= code 304)
                            (format "Content-Type: %s\r\nContent-Length: %d\r\n" type (length b)))
                          (or headers "Cache-Control: no-store\r\n")
                          "Connection: close\r\n"
                          "X-Content-Type-Options: nosniff\r\nReferrer-Policy: no-referrer\r\n\r\n")
             b)
        (process-send-eof proc)))))

(defun xide-relay--reply-json (proc code json)
  (xide-relay--reply proc code "application/json; charset=utf-8" json))

(defun xide-relay--error (proc code text)
  (xide-relay--reply-json proc code (json-serialize (list :error text))))

(defun xide-relay--sentinel (proc event)
  "Note that PROC opened, or forget it once it is closed."
  (cond
   ((string-prefix-p "open" event) (push (cons (float-time) proc) xide-relay--conns))
   ((not (process-live-p proc))
    (xide-relay--said proc)
    (setq xide-relay--streams (assq-delete-all proc xide-relay--streams)
          xide-relay--phones (delq (process-get proc :phone) xide-relay--phones))
    (xide-relay--phones-changed))))

(defun xide-relay--said (proc)
  "PROC has said what it wants."
  (setq xide-relay--conns (cl-delete proc xide-relay--conns :key #'cdr)))

(defun xide-relay--filter (proc chunk)
  "Take CHUNK from the phone at PROC: a request, or messages on its WebSocket."
  (condition-case err
      (if (process-get proc :phone) (xide-relay--frames proc chunk)
        (unless (process-get proc :done) (xide-relay--request proc chunk)))
    (error (message "XIDE relay: %s" (error-message-string err))
           (if (process-get proc :phone) (delete-process proc)
             (xide-relay--error proc 500 (error-message-string err))))))

(defun xide-relay--request (proc chunk)
  "Collect a request on PROC; answer it once complete."
  (let ((buf (concat (process-get proc :in) chunk)))
    (process-put proc :in buf)
    (if (> (length buf) xide-relay--max-request)
        (progn (process-put proc :done t) (xide-relay--error proc 413 "request too large"))
      (when-let* ((end (string-search "\r\n\r\n" buf)))
        (let* ((lines (split-string (substring buf 0 end) "\r\n"))
               (start (split-string (car lines) " "))
               (headers (delq nil (mapcar (lambda (l)
                                            (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*\\)" l)
                                              (cons (downcase (match-string 1 l)) (match-string 2 l))))
                                          (cdr lines))))
               (len (string-to-number (or (cdr (assoc "content-length" headers)) "0")))
               (body (substring buf (+ end 4))))
          (when (>= (length body) len)
            (process-put proc :done t)
            (process-put proc :in nil)
            (xide-relay--said proc)
            (xide-relay--handle proc (car start) (or (cadr start) "/") headers
                                (decode-coding-string (substring body 0 len) 'utf-8-unix))))))))

(defun xide-relay--handle (proc method path headers body)
  "Answer the request METHOD PATH on PROC."
  (let* ((i (string-search "?" path))
         (query (if i (substring path i) ""))
         (path (if i (substring path 0 i) path))
         (file (and (equal method "GET") (gethash (if (equal path "/index.html") "/" path) xide-relay--files)))
         (auth (or (cdr (assoc "authorization" headers)) ""))
         (dev (xide-relay--device (cond ((string-match "\\`Bearer +\\(.+\\)" auth) (match-string 1 auth))
                                        ((string-match "[?&]t=\\([0-9a-f]+\\)" query) (match-string 1 query))))))
    (cond
     (file (xide-relay--reply-file proc file headers))
     ((equal path "/api/ws") (xide-relay--open-socket proc headers))
     ((and (equal method "POST") (equal path "/api/pair")) (xide-relay--pass proc method path nil body))
     ((not (string-prefix-p "/api/" path)) (xide-relay--error proc 404 "not found"))
     ((not dev) (xide-relay--error proc 401 "not paired"))
     ;; is anyone there?
     ((equal path "/api/up") (xide-relay--reply-json proc 200 (format "{\"busy\":%d}" (or (xide-relay--busy) 0))))
     ((equal path "/api/events") (xide-relay--open-stream proc dev))
     ((equal path "/api/state")
      ;; as it is now; as it was last, when Emacs is busy
      (let ((answer (lambda (&rest _) (xide-relay--reply-json proc 200 (xide-relay--state dev nil)))))
        (if (xide-relay--busy) (funcall answer)
          (process-put proc :late answer)
          (xide-relay--ask proc answer 'ping t))))
     (t (xide-relay--pass proc method path dev body)))))

(defun xide-relay--reply-file (proc file headers)
  "Answer PROC with FILE, one of `xide-relay--files', as HEADERS ask for it.
The phone keeps it, and asks each time whether it is still the same: the
page, sent whole, would hold up the fleet for seconds on a bad line."
  (pcase-let* ((`(,type ,body ,tag . ,packed) file)
               (asks (lambda (header what) (string-search what (or (cdr (assoc header headers)) ""))))
               (more (concat "Cache-Control: no-cache\r\nVary: Accept-Encoding\r\nETag: W/\"" tag "\"\r\n"
                             (when (string-prefix-p "text/html" type) (xide-relay--page-headers headers)))))
    (cond
     ((funcall asks "if-none-match" tag) (xide-relay--reply proc 304 type "" more))
     ((and (string-prefix-p "text/" type) (funcall asks "accept-encoding" "gzip")
           (if (eq packed 'not-yet) (setf (nthcdr 3 file) (xide-relay--pack body)) packed))
      (xide-relay--reply proc 200 type (nthcdr 3 file) (concat more "Content-Encoding: gzip\r\n")))
     (t (xide-relay--reply proc 200 type body more)))))

(defun xide-relay--pack (bytes)
  "BYTES as gzip packs them, or nil when there is none here."
  (when-let* ((gzip (or (executable-find "gzip")
                        ;; Git for Windows has one, though not in the PATH
                        (when-let* ((git (executable-find "git")))
                          (locate-file "gzip" (mapcar (lambda (dir) (expand-file-name dir (file-name-directory git)))
                                                      '("../usr/bin" "../../usr/bin"))
                                       exec-suffixes #'file-executable-p)))))
    (ignore-errors
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert bytes)
        (let ((coding-system-for-read 'no-conversion) (coding-system-for-write 'no-conversion))
          ;; (what it has to say about a GZIP in the environment is not the page)
          (and (eq 0 (call-process-region nil nil gzip t '(t nil) nil "-9nc"))
               (buffer-string)))))))

(defun xide-relay--page-headers (headers)
  "The page's security policy; HEADERS are those of the request.
Safari does not take a WebSocket for \\='self: its address is named."
  (let ((host (or (cdr (assoc "host" headers)) "")))
    (concat "Content-Security-Policy: default-src 'self'; script-src 'self' 'unsafe-inline'; "
            "style-src 'self' 'unsafe-inline'; img-src 'self' data:; frame-ancestors 'none'; connect-src 'self'"
            (if (string-match-p "\\`[][A-Za-z0-9.:-]+\\'" host) (format " wss://%s ws://%s" host host) "")
            "\r\n")))

(defun xide-relay--pass (proc method path dev body)
  "Ask Emacs what the request on PROC asks; its answer goes to PROC."
  (xide-relay--ask proc (lambda (code json) (xide-relay--reply-json proc code json))
                   'ask method path (plist-get dev :id) body))

(defun xide-relay--state (dev changed)
  "The whole fleet as JSON, for DEV; CHANGED: agents whose conversation moved."
  (pcase-let ((`(,time ,rest ,agents) xide-relay--fleet))
    (concat (format "{\"now\":%.3f,\"at\":%.3f,\"ping\":%s,\"busy\":%d,\"device\":%s,\"changed\":%s,\"agents\":["
                    (float-time) time xide-relay-ping-interval (or (xide-relay--busy) 0)
                    (xide-relay--device-json dev) (json-serialize (vconcat changed)))
            (mapconcat #'cddr agents ",") "],"
            (substring (cdr rest) 1))))

(defun xide-relay--device-json (dev)
  (json-serialize (list :name (or (plist-get dev :name) "") :control (if (plist-get dev :control) t :false))))

;; Server-Sent Events: the whole fleet when it changes, and a heartbeat

(defun xide-relay--event (event json)
  (xide-relay--utf8 (format "event: %s\ndata: %s\n\n" event json)))

(defun xide-relay--open-stream (proc dev)
  "Turn PROC into an event stream for DEV."
  (when (xide-relay-write
         proc (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nCache-Control: no-store\r\n"
                      "Connection: keep-alive\r\nX-Accel-Buffering: no\r\n\r\nretry: 3000\n\n")
         (xide-relay--event "state" (xide-relay--state dev nil)))
    (push (cons proc dev) xide-relay--streams)
    (xide-relay--phones-changed)
    (xide-relay--ask nil #'ignore 'ping t)))

(defun xide-relay--to-streams (event json)
  "Send EVENT to the phones that listen over HTTP.
JSON is its data, or a function that makes it for a device."
  (dolist (s (copy-sequence xide-relay--streams))
    (xide-relay-write (car s) (xide-relay--event event (if (functionp json) (funcall json (cdr s)) json)))))

;;;; WebSocket

(defun xide-relay--open-socket (proc headers)
  "Turn PROC into a WebSocket; who it is, its first message says."
  (let ((key (cdr (assoc "sec-websocket-key" headers))))
    (if (not (and key (equal (downcase (or (cdr (assoc "upgrade" headers)) "")) "websocket")))
        (xide-relay--error proc 400 "a WebSocket is expected here")
      (process-put proc :phone (xide-relay-phone--make :proc proc))
      (push (cons (float-time) proc) xide-relay--conns)
      (xide-relay-write
       proc (concat "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                    "Sec-WebSocket-Accept: "
                    (base64-encode-string
                     (secure-hash 'sha1 (concat key "258EAFA5-E914-47DA-95CA-C5AB0DC85B11") nil nil t))
                    "\r\n\r\n")))))

(defun xide-relay--frame (op data)
  "A WebSocket frame: opcode OP, DATA in bytes."
  (let ((n (length data)))
    (concat (unibyte-string (logior #x80 op))
            (cond ((< n 126) (unibyte-string n))
                  ((< n 65536) (unibyte-string 126 (ash n -8) (logand n 255)))
                  (t (apply #'unibyte-string 127
                            (mapcar (lambda (s) (logand (ash n (- s)) 255)) '(56 48 40 32 24 16 8 0)))))
            data)))

(defun xide-relay--next-frame (proc)
  "Take the next WebSocket frame off what PROC sent: (OPCODE FIN DATA).
nil when it is not all here yet."
  (let* ((buf (process-get proc :in)) (n (length buf))
         (len (and (>= n 2) (logand (aref buf 1) 127)))
         (ext (pcase len (126 2) (127 8) (_ 0)))
         (at (+ 6 ext)))                ; where the data starts, after its mask
    (when (and len (>= n at))
      (when (> ext 0)
        (setq len 0)
        (dotimes (i ext) (setq len (+ (* 256 len) (aref buf (+ 2 i))))))
      ;; a phone's frames are masked
      (when (or (> len xide-relay--max-request) (zerop (logand (aref buf 1) 128)))
        (error "Bad WebSocket frame"))
      (when (>= n (+ at len))
        (let ((data (substring buf at (+ at len))) (mask (- at 4)) (first (aref buf 0)))
          (dotimes (i len)
            (aset data i (logxor (aref data i) (aref buf (+ mask (logand i 3))))))
          (process-put proc :in (substring buf (+ at len)))
          (list (logand first 15) (/= 0 (logand first 128)) data))))))

(defun xide-relay--frames (proc chunk)
  "Take the WebSocket frames that CHUNK completes on PROC."
  (process-put proc :in (concat (process-get proc :in) chunk))
  (let (frame)
    (while (and (process-live-p proc) (setq frame (xide-relay--next-frame proc)))
      (pcase-let ((`(,op ,fin ,data) frame))
        (pcase op
          ((or 0 1 2)
           (let ((all (concat (process-get proc :part) data)))
             (process-put proc :part (unless fin all))
             (when (> (length all) xide-relay--max-request) (error "Message too large"))
             (when fin
               (xide-relay--hear (process-get proc :phone)
                                 (json-parse-string (decode-coding-string all 'utf-8-unix)
                                                    :object-type 'alist)))))
          (8 (xide-relay-write proc (xide-relay--frame 8 (substring data 0 (min 2 (length data)))))
             (delete-process proc))
          (9 (xide-relay-write proc (xide-relay--frame 10 data))))))))

(defun xide-relay--say (phone type &optional fields)
  "Send PHONE a message of TYPE; FIELDS: its other fields, as JSON."
  (xide-relay-write (xide-relay-phone-proc phone)
                    (xide-relay--frame 1 (xide-relay--utf8
                                          (concat "{\"t\":\"" type "\"" (and fields ",") fields "}")))))

(defun xide-relay--hear (phone msg)
  "Do what MSG from PHONE says."
  (setf (xide-relay-phone-heard phone) (float-time))
  (pcase (alist-get 't msg)
    ("hello" (xide-relay--hello phone msg))
    ((guard (not (xide-relay-phone-device phone))) (error "Not paired"))
    ("ping" (xide-relay--say phone "pong"))
    ("ack" (when (eql (alist-get 'n msg) (xide-relay-phone-update phone))
             (setf (xide-relay-phone-update phone) nil)
             (xide-relay--update phone)))
    ("watch" (xide-relay--watch phone msg)
             (xide-relay--update phone))
    ("req" (let ((id (alist-get 'id msg)) (body (assq 'b msg)))
             (xide-relay--ask nil (lambda (code json)
                                    (xide-relay--say phone "res" (format "\"id\":%d,\"s\":%d,\"b\":%s" id code json)))
                              'ask (if body "POST" "GET") (concat "/" (alist-get 'p msg))
                              (plist-get (xide-relay-phone-device phone) :id)
                              (if body (json-serialize (cdr body)) "")))))
  (xide-relay--phones-changed))

(defun xide-relay--hello (phone msg)
  "Let PHONE in, if the token in MSG is that of a paired device.
MSG also says what the page has already, so only the rest is sent."
  (let ((dev (xide-relay--device (alist-get 'token msg)))
        (has (xide-relay-phone-agents phone)))
    (xide-relay--said (xide-relay-phone-proc phone))
    (if (not dev)
        (progn (xide-relay--say phone "bye" "\"why\":\"unpaired\"")
               (delete-process (xide-relay-phone-proc phone)))
      ;; the socket the page had before: it has given it up
      (let ((tab (alist-get 'tab msg)))
        (dolist (p (copy-sequence xide-relay--phones))
          (when (and tab (not (eq p phone)) (equal tab (xide-relay-phone-tab p)))
            (delete-process (xide-relay-phone-proc p))))
        (setf (xide-relay-phone-tab phone) tab))
      (clrhash has)
      (seq-do (lambda (a) (puthash (aref a 0) (list (aref a 1)) has)) (alist-get 'agents msg))
      (setf (xide-relay-phone-device phone) dev
            (xide-relay-phone-v phone) (alist-get 'v msg)
            (xide-relay-phone-rest phone) (alist-get 'rest msg)
            (xide-relay-phone-order phone) (mapcar (lambda (a) (aref a 0)) (alist-get 'agents msg))
            (xide-relay-phone-update phone) nil
            (xide-relay-phone-busy phone) (and (xide-relay--busy) t))
      (cl-pushnew phone xide-relay--phones)
      (xide-relay--say phone "welcome"
                       (format "\"page\":%s,\"busy\":%d,\"device\":%s" (json-serialize (or xide-relay--page ""))
                               (or (xide-relay--busy) 0) (xide-relay--device-json dev)))
      (when-let* ((note (alist-get 'note msg)))
        (funcall xide-relay-tell (list 'note (plist-get dev :id) note)))
      (xide-relay--watch phone (alist-get 'watch msg))
      (xide-relay--update phone)
      ;; and what changed since Emacs last told
      (xide-relay--ask nil #'ignore 'ping t))))

(defun xide-relay--watch (phone msg)
  "PHONE shows the conversation of the agent `id' in MSG, if any, or the map
of the agent `map'.  It has the messages `have' of the conversation, or
others by now, if an update was on its way to it: then it gets them all."
  (let ((id (alist-get 'id msg)) (have (alist-get 'have msg)))
    (setf (xide-relay-phone-map phone) (alist-get 'map msg)
          (xide-relay-phone-map-moved phone) nil
          (xide-relay-phone-watch phone) id
          (xide-relay-phone-text phone) nil
          (xide-relay-phone-talk phone)
          (if (and have (not (and (xide-relay-phone-update phone) (equal id (xide-relay-phone-brings phone)))))
              (append have nil)
            'none))))

(defun xide-relay--update (phone)
  "Send PHONE what it does not have; once it has taken what it was sent last."
  (when (and xide-relay--fleet (not (xide-relay-phone-update phone)))
    (when-let* ((parts (delq nil (list (xide-relay--fleet-for phone) (xide-relay--talk-for phone)
                                       (xide-relay--text-for phone)
                                       (and (xide-relay-phone-map-moved phone) "\"map\":true")))))
      (let ((n (cl-incf xide-relay--n)))
        (setf (xide-relay-phone-update phone) n (xide-relay-phone-map-moved phone) nil)
        (xide-relay--say phone "up" (format "\"n\":%d,%s" n (string-join parts ",")))))))

(defun xide-relay--fields (new)
  "NEW, a list of (KEY . JSON), as the fields of a JSON object."
  (mapconcat (lambda (x) (concat (json-serialize (car x)) ":" (cdr x))) new ","))

(defun xide-relay--fleet-for (phone)
  "The fleet as a field for PHONE, with what it does not have; nil when it has
it all.  Of an agent it knows it gets what is different."
  (pcase-let* ((`(,time ,rest ,agents) xide-relay--fleet)
               (has (xide-relay-phone-agents phone)) (v (xide-relay-phone-v phone))
               (order (mapcar #'car agents))
               (new-order (not (equal order (xide-relay-phone-order phone))))
               (new-rest (not (equal (car rest) (xide-relay-phone-rest phone))))
               (new nil) (set nil))
    (pcase-dolist (`(,id ,hash . ,json) agents)
      (let ((had (gethash id has)))
        (cond ((equal (car had) hash))
              ((not v) (push (cons id json) new))
              ((cdr had) (push (cons id (format "[\"%s\",%s]" hash (xide-relay--different (cdr had) json))) set))
              (t (push (cons id (format "[\"%s\",%s]" hash json)) new)))))
    (clrhash has)
    (dolist (a agents) (puthash (car a) (cdr a) has))
    (when (or new set new-rest new-order)
      (setf (xide-relay-phone-order phone) order (xide-relay-phone-rest phone) (car rest))
      (concat (format "\"fleet\":{\"now\":%.3f,\"at\":%.3f" (float-time) time)
              (cond ((not v)
                     (concat ",\"agents\":"
                             (json-serialize (vconcat (mapcar (lambda (a) (vector (car a) (cadr a))) agents)))))
                    (new-order (concat ",\"order\":" (json-serialize (vconcat order)))))
              (and (or new (not v)) (format ",\"new\":{%s}" (xide-relay--fields new)))
              (and set (format ",\"set\":{%s}" (xide-relay--fields set)))
              (and new-rest (format ",\"rest\":%s,\"restHash\":\"%s\"" (cdr rest) (car rest)))
              "}"))))

(defun xide-relay--different (old new)
  "The fields of the object NEW that are not so in OLD, all three as JSON.
OLD and NEW have the same fields."
  (pcase-let ((`(,old ,new) (mapcar (lambda (s) (json-parse-string s :object-type 'alist :null-object :null
                                                                   :false-object :false))
                                    (list old new))))
    (json-serialize (seq-remove (lambda (field) (equal field (assq (car field) old))) new)
                    :null-object :null :false-object :false)))

(defun xide-relay--goes-on (had list)
  "How LIST goes on from HAD: (DROP . KEEP).
Without its first DROP elements HAD starts with the KEEP that LIST starts with."
  (let ((best (cons 0 0)) (drop 0))
    (while had
      (let ((keep 0) (a had) (b list))
        (while (and a b (equal (car a) (car b)))
          (setq keep (1+ keep) a (cdr a) b (cdr b)))
        (when (> keep (cdr best)) (setq best (cons drop keep))))
      (setq had (cdr had) drop (1+ drop)))
    best))

(defun xide-relay--talk-for (phone)
  "The conversation PHONE shows as a field, with the messages it does not have."
  (let* ((id (xide-relay-phone-watch phone))
         (talk (and id (gethash id xide-relay--talks)))
         (list (mapcar #'car (cdr talk)))
         (had (xide-relay-phone-talk phone)))
    (setf (xide-relay-phone-brings phone) nil)
    (when (and talk (not (equal had list)))
      (setf (xide-relay-phone-talk phone) list (xide-relay-phone-brings phone) id)
      (let* ((had (and (listp had) had))
             (from (if (xide-relay-phone-v phone) (xide-relay--goes-on had list) '(0 . 0))))
        (format "\"talk\":{\"id\":%s,%s\"list\":%s,\"new\":{%s}}" (json-serialize id)
                (if (zerop (cdr from)) "" (format "\"from\":[%d,%d]," (car from) (cdr from)))
                (json-serialize (vconcat (nthcdr (cdr from) list)))
                (xide-relay--fields
                 (mapcar (lambda (m) (cons (car m) (xide-relay--unsaid (cdr m) (xide-relay-phone-text phone))))
                         (delete-dups (seq-remove (lambda (m) (member (car m) had)) (cdr talk))))))))))

(defun xide-relay--unsaid (json text)
  "The message JSON for a phone that saw it written up to TEXT: without that."
  (or (and text (not (string-empty-p text))
           (let* ((m (json-parse-string json :object-type 'alist)) (all (alist-get 'text m)))
             (and (equal (alist-get 'role m) "assistant") (string-prefix-p text all)
                  (json-serialize (list :role "assistant" :more (substring all (length text)))))))
      json))

(defun xide-relay--text-for (phone)
  "The reply that the agent PHONE shows is writing, as a field: more of it, or
all there is.  nil when PHONE has that."
  (let* ((id (xide-relay-phone-watch phone))
         (text (and id (xide-relay-phone-v phone) (car (gethash id xide-relay--talks))))
         (had (xide-relay-phone-text phone)))
    (when (and text (not (equal had text)))
      (setf (xide-relay-phone-text phone) text)
      (let ((more (and had (not (string-empty-p had)) (string-prefix-p had text))))
        (format "\"%s\":{\"id\":%s,\"text\":%s}" (if more "more" "text") (json-serialize id)
                (json-serialize (if more (substring text (length had)) text)))))))

;;;; From Emacs

(defun xide-relay-receive (msg)
  "Take MSG, a list, from Emacs."
  (pcase msg
    (`(fleet ,time ,rest ,agents ,changed ,talks)
     (dolist (talk talks) (xide-relay--keep-talk talk))
     (setq xide-relay--fleet
           (list time (cons (xide-relay--hash rest) rest)
                 (mapcar (lambda (a) (cl-list* (car a) (xide-relay--hash (cdr a)) (cdr a))) agents)))
     (dolist (id (hash-table-keys xide-relay--talks))
       (unless (assoc id agents) (remhash id xide-relay--talks)))
     (dolist (p (copy-sequence xide-relay--phones))
       (when (member (xide-relay-phone-map p) changed) (setf (xide-relay-phone-map-moved p) t))
       (xide-relay--update p))
     (xide-relay--to-streams "state" (lambda (dev) (xide-relay--state dev changed))))
    (`(talk . ,talk)
     (xide-relay--keep-talk talk)
     (mapc #'xide-relay--update (copy-sequence xide-relay--phones)))
    (`(more ,id ,text)
     (when-let* ((talk (gethash id xide-relay--talks)))
       (setcar talk (concat (car talk) text))
       (mapc #'xide-relay--update (copy-sequence xide-relay--phones))))
    (`(answer ,n . ,answer)
     (when-let* ((ask (gethash n xide-relay--asks)))
       (remhash n xide-relay--asks)
       (apply (nth 1 ask) answer)
       (xide-relay--tell-busy)))
    (`(devices ,devices)
     (setq xide-relay--devices devices)
     ;; revoked: its open page is cut off
     (let ((known (lambda (d) (seq-find (lambda (x) (equal (plist-get x :hash) (plist-get d :hash))) devices))))
       (dolist (p (copy-sequence xide-relay--phones))
         (unless (funcall known (xide-relay-phone-device p))
           (xide-relay--say p "bye" "\"why\":\"unpaired\"")
           (delete-process (xide-relay-phone-proc p))))
       (dolist (s (copy-sequence xide-relay--streams))
         (unless (funcall known (cdr s)) (delete-process (car s))))))
    (`(files ,page ,files)
     (setq xide-relay--page page)
     (pcase-dolist (`(,path ,type ,body ,base64) files)
       (let ((bytes (if base64 (base64-decode-string body) (xide-relay--utf8 body))))
         (puthash path (cons type (cons bytes (cons (secure-hash 'sha1 bytes) 'not-yet))) xide-relay--files))))
    (`(listen ,host ,port) (xide-relay--listen-soon host port 0))
    (`(bye ,why) (xide-relay-stop why))))

(defun xide-relay--keep-talk (talk)
  "Keep TALK, a conversation from Emacs: ((AGENT-ID . TEXT) MESSAGE...).
From an Emacs that runs an older XIDE it is (AGENT-ID MESSAGE...)."
  (let ((of (ensure-list (car talk))))
    (puthash (car of) (cons (or (cdr of) "") (mapcar (lambda (m) (cons (xide-relay--hash m) m)) (cdr talk)))
             xide-relay--talks)))

(defun xide-relay--phones-changed ()
  "Tell Emacs which phones are here, and the agents they show, if that changed.
A phone is (DEVICE-ID AWAKE): asleep, its page still open, it says nothing."
  (let* ((now (float-time))
         (here (append (mapcar (lambda (p) (list (plist-get (xide-relay-phone-device p) :id)
                                                 (< (- now (xide-relay-phone-heard p)) 40)))
                               xide-relay--phones)
                       (mapcar (lambda (s) (list (plist-get (cdr s) :id) t)) xide-relay--streams)))
         (watched (delete-dups (delq nil (mapcar #'xide-relay-phone-watch xide-relay--phones)))))
    (unless (equal here xide-relay--told)
      (setq xide-relay--told here)
      (funcall xide-relay-tell (list 'phones here)))
    (unless (equal watched xide-relay--watched)
      (setq xide-relay--watched watched)
      (funcall xide-relay-tell (list 'watch watched)))))

(defun xide-relay--tell-busy ()
  "Tell the phones when Emacs is busy, and when it is no longer."
  (let ((busy (xide-relay--busy)))
    (dolist (p (copy-sequence xide-relay--phones))
      (unless (eq (and busy t) (xide-relay-phone-busy p))
        (setf (xide-relay-phone-busy p) (and busy t))
        (xide-relay--say p "busy" (format "\"for\":%d" (or busy 0)))))))

;;;; Listening

(defun xide-relay-listen (host port)
  "Listen for phones on HOST and PORT."
  (setq xide-relay--server
        (make-network-process :name "xide-relay" :server 64 :host host :service port
                              :family 'ipv4 :coding 'binary :noquery t
                              :filter #'xide-relay--filter :sentinel #'xide-relay--sentinel))
  (unless xide-relay--timer
    (setq xide-relay--timer (run-with-timer 1 1 #'xide-relay--tick))))

(defun xide-relay--listen-soon (host port tries)
  "Listen on HOST and PORT, or keep trying: an XIDE that ends may still hold it."
  (condition-case err
      (progn (xide-relay-listen host port)
             (funcall xide-relay-tell '(listening)))
    (error (when (= tries 4) (funcall xide-relay-tell (list 'no-port (error-message-string err))))
           (run-with-timer (if (< tries 40) 0.5 5) nil #'xide-relay--listen-soon host port (1+ tries)))))

(defun xide-relay-stop (why)
  "Close all connections, telling the phones WHY (\"off\", \"closed\")."
  (let ((bye (format "\"why\":\"%s\"" why)))
    (when (timerp xide-relay--timer) (cancel-timer xide-relay--timer))
    (when (processp xide-relay--server) (delete-process xide-relay--server))
    (dolist (p (copy-sequence xide-relay--phones))
      (xide-relay--say p "bye" bye)
      (delete-process (xide-relay-phone-proc p)))
    (xide-relay--to-streams "bye" (concat "{" bye "}"))
    (dolist (s (copy-sequence xide-relay--streams)) (delete-process (car s)))
    (dolist (c (copy-sequence xide-relay--conns)) (delete-process (cdr c)))
    (clrhash xide-relay--asks)
    (clrhash xide-relay--talks)
    (setq xide-relay--timer nil xide-relay--server nil xide-relay--phones nil
          xide-relay--streams nil xide-relay--conns nil xide-relay--told nil
          xide-relay--watched nil)))

(defun xide-relay--tick ()
  "Every second: is Emacs there, who waits too long, who is gone."
  (let ((now (float-time)))
    ;; Emacs is asked for a sign of life, more often while a phone looks
    (when (and (zerop (hash-table-count xide-relay--asks))
               (>= (- now xide-relay--pinged) (if (seq-some #'cadr xide-relay--told) 5 15)))
      (setq xide-relay--pinged now)
      (xide-relay--ask nil #'ignore 'ping nil))
    (xide-relay--tell-busy)
    ;; over HTTP nobody waits longer than a browser does; asked again with
    ;; the same id, Emacs gives the answer it had not given yet
    (dolist (a (hash-table-values xide-relay--asks))
      (when-let* ((proc (nth 2 a)))
        (let ((late (process-get proc :late)))
          (when (> (- now (car a)) (if late 1.5 20))
            (setf (nth 1 a) #'ignore (nth 2 a) nil)
            (if late (funcall late)
              (xide-relay--reply-json proc 503 (format "{\"error\":\"XIDE is busy\",\"busy\":%d}"
                                                       (- now (car a)))))))))
    (when (and xide-relay--streams (>= (- now xide-relay--beat) xide-relay-ping-interval))
      (setq xide-relay--beat now)
      (xide-relay--to-streams "ping" (format "{\"now\":%.3f,\"busy\":%d}" now (or (xide-relay--busy) 0))))
    (dolist (c (copy-sequence xide-relay--conns))
      (when (> (- now (car c)) 20) (delete-process (cdr c))))
    ;; asleep for long, its page suspended: it comes back with a new socket
    (dolist (p (copy-sequence xide-relay--phones))
      (when (> (- now (xide-relay-phone-heard p)) 300) (delete-process (xide-relay-phone-proc p))))
    (xide-relay--phones-changed)))

;;;; The process of its own

(defvar read-process-output-max)
(defvar process-error-pause-time)

(defun xide-relay-main ()
  "Serve the phones for the Emacs that started this process.
It says on standard input where to connect: a port and a secret."
  (pcase-let ((`(,port ,secret . ,vars) (car (read-from-string (read-string "")))))
    (pcase-dolist (`(,var . ,val) vars) (set var val))
    (setq read-process-output-max 1048576 process-error-pause-time 0 gc-cons-threshold 8000000
          ;; an error ends neither this process nor the other phones
          command-error-function (lambda (data context _) (message "%s%s" context (error-message-string data))))
    (let ((link (make-network-process
                 :name "xide-link" :host "127.0.0.1" :service port :family 'ipv4 :coding 'binary :noquery t
                 :filter (lambda (p chunk)
                           (xide-relay-lines p chunk (lambda (l) (xide-relay-receive (xide-relay-read l)))))
                 :sentinel (lambda (p _) (unless (process-live-p p) (kill-emacs 0))))))
      (add-hook 'kill-emacs-hook (lambda () (xide-relay-stop "closed")))
      (setq xide-relay-tell (lambda (msg) (process-send-string link (xide-relay-line msg))))
      (process-send-string link (concat secret "\n"))
      ;; a second at most: a longer wait does not see the timers that a
      ;; timer sets (to try the port again)
      (while t (accept-process-output nil 1)))))

(provide 'xide-relay)
;;; xide-relay.el ends here
