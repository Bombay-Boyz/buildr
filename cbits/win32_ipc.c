#ifdef _WIN32
#include <windows.h>

/*
 * Atomic Win32 call + GetLastError() wrappers (R-C02).
 * Prevents GHC's -threaded RTS from migrating a green thread onto a
 * different worker OS thread between a Win32 call and its thread-local
 * GetLastError() read, without spawning bound forkOS threads or breaking
 * overlapped IRP lifetimes.
 */

BOOL buildr_connect_named_pipe(HANDLE h, LPOVERLAPPED ov, DWORD *out_err) {
    BOOL ok = ConnectNamedPipe(h, ov);
    *out_err = ok ? 0 : GetLastError();
    return ok;
}

BOOL buildr_read_file(HANDLE h, LPVOID buf, DWORD len, LPDWORD nread, LPOVERLAPPED ov, DWORD *out_err) {
    BOOL ok = ReadFile(h, buf, len, nread, ov);
    *out_err = ok ? 0 : GetLastError();
    return ok;
}

BOOL buildr_write_file(HANDLE h, LPCVOID buf, DWORD len, LPDWORD nwritten, LPOVERLAPPED ov, DWORD *out_err) {
    BOOL ok = WriteFile(h, buf, len, nwritten, ov);
    *out_err = ok ? 0 : GetLastError();
    return ok;
}

BOOL buildr_get_overlapped_result(HANDLE h, LPOVERLAPPED ov, LPDWORD nbytes, BOOL wait_flag, DWORD *out_err) {
    BOOL ok = GetOverlappedResult(h, ov, nbytes, wait_flag);
    *out_err = ok ? 0 : GetLastError();
    return ok;
}

BOOL buildr_peek_named_pipe(HANDLE h, LPDWORD avail, DWORD *out_err) {
    DWORD n = 0;
    BOOL ok = PeekNamedPipe(h, NULL, 0, NULL, &n, NULL);
    if (avail) {
        *avail = n;
    }
    *out_err = ok ? 0 : GetLastError();
    return ok;
}
#endif
