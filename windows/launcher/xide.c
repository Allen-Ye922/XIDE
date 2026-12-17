/* XIDE.exe: start the bundled Emacs with XIDE.
 *
 *   XIDE.exe [DIR]   open the XIDE cockpit (on project DIR when given)
 *
 * Emacs on Windows takes %APPDATA% as its home when HOME is not set, and
 * passes that HOME on to git and Claude Code, which then miss the user's
 * ~/.gitconfig and ~/.claude sign-in.  So when HOME is unset we set it to
 * %USERPROFILE%, as Git Bash does, before starting Emacs.
 */
#define WIN32_LEAN_AND_MEAN
#ifndef UNICODE
#define UNICODE
#endif
#ifndef _UNICODE
#define _UNICODE
#endif
#include <windows.h>
#include <wchar.h>

static const wchar_t *skip_argv0(const wchar_t *cmd)
{
    if (*cmd == L'"') {
        cmd++;
        while (*cmd && *cmd != L'"') cmd++;
        if (*cmd) cmd++;
    } else {
        while (*cmd && *cmd != L' ' && *cmd != L'\t') cmd++;
    }
    while (*cmd == L' ' || *cmd == L'\t') cmd++;
    return cmd;
}

int WINAPI wWinMain(HINSTANCE inst, HINSTANCE prev, PWSTR args_unused, int show)
{
    wchar_t dir[MAX_PATH], exe[MAX_PATH + 64], home[MAX_PATH];
    (void)inst; (void)prev; (void)args_unused; (void)show;

    DWORD n = GetModuleFileNameW(NULL, dir, MAX_PATH);
    if (n == 0 || n >= MAX_PATH) return 1;
    wchar_t *slash = wcsrchr(dir, L'\\');
    if (slash) *slash = 0;

    if (GetEnvironmentVariableW(L"HOME", NULL, 0) == 0 &&
        GetEnvironmentVariableW(L"USERPROFILE", home, MAX_PATH) > 0)
        SetEnvironmentVariableW(L"HOME", home);

    _snwprintf(exe, sizeof exe / sizeof *exe, L"%ls\\emacs\\bin\\runemacs.exe", dir);
    exe[sizeof exe / sizeof *exe - 1] = 0;

    const wchar_t *rest = skip_argv0(GetCommandLineW());
    size_t len = wcslen(exe) + wcslen(rest) + 32;
    wchar_t *cmdline = HeapAlloc(GetProcessHeap(), 0, len * sizeof(wchar_t));
    if (!cmdline) return 1;
    _snwprintf(cmdline, len, L"\"%ls\" --xide %ls", exe, rest);
    cmdline[len - 1] = 0;

    /* runemacs.exe starts emacs.exe without a console window. */
    STARTUPINFOW si;
    PROCESS_INFORMATION pi;
    ZeroMemory(&si, sizeof si);
    si.cb = sizeof si;
    if (!CreateProcessW(exe, cmdline, NULL, NULL, FALSE, 0,
                        NULL, NULL, &si, &pi)) {
        wchar_t msg[MAX_PATH + 128];
        _snwprintf(msg, sizeof msg / sizeof *msg,
                   L"Could not start Emacs:\n%ls\n\nError %lu", exe, GetLastError());
        msg[sizeof msg / sizeof *msg - 1] = 0;
        MessageBoxW(NULL, msg, L"XIDE", MB_ICONERROR);
        return 1;
    }
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    return 0;
}
