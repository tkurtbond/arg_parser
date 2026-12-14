/* arg_parser_host.c - the part of Arg_Parser written in C: the width of
   the terminal on a file descriptor, for the usage.

   On Unix the request and the structure differ between Linux and the
   BSDs, which the system's headers know; on MS Windows the console's
   window is asked instead.  Either way the answer is 0 when fd is not a
   terminal, and is held to at most 9999. */

static int held(int columns) {
  return columns < 0 ? 0 : columns > 9999 ? 9999 : columns;
}

#ifdef _WIN32
#include <windows.h>

int arg_parser_host_columns(int fd) {
  CONSOLE_SCREEN_BUFFER_INFO info;
  HANDLE h = GetStdHandle(fd == 2 ? STD_ERROR_HANDLE : STD_OUTPUT_HANDLE);
  if (h == NULL || h == INVALID_HANDLE_VALUE
      || !GetConsoleScreenBufferInfo(h, &info))
    return 0;
  return held(info.srWindow.Right - info.srWindow.Left + 1);
}

#else
#include <sys/ioctl.h>

int arg_parser_host_columns(int fd) {
  struct winsize w;
  if (ioctl(fd, TIOCGWINSZ, &w) != 0) return 0;
  return held(w.ws_col);
}
#endif
