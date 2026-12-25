#include <clipboard.h>

#include <error.h>
#include <stdlib.h>

#ifdef _WIN32
#include <stdio.h>

int set_clipboard (const char* str) {
    const char* program = "clip.exe";
    if (str == NULL) { return 1; }

    FILE* clipboard = _popen(program, "w");
    if (clipboard == NULL) {
        copy_errbuf(errmsg, program);
        return CLIPBOARD_PROGRAM_NOT_FOUND;
    }

    size_t length = strlen(str);
    int write_failed = fwrite(str, 1, length, clipboard) != length;
    int status = _pclose(clipboard);
    if (write_failed || status != 0) {
        copy_errbuf(errmsg, program);
        return CLIPBOARD_PROGRAM_NOT_FOUND;
    }
    return 0;
}

#else
#include <fcntl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

int set_clipboard (char* str) {
    const char* wayland_display = getenv("WAYLAND_DISPLAY");
    if (wayland_display == NULL || *wayland_display == '\0') {
        return CLIPBOARD_LINUX_UNSUPPORTED;
    }

    char* const argv[] = { "wl-copy", "--", str, NULL };
    const char* progname = argv[0];

    int child_pid = fork();
    if (child_pid < 0) {
        return FORK_FAILURE;
    }
    if (child_pid == 0) {
        if (execvp(progname, argv) < 0) exit(CLIPBOARD_EXEC_FAILURE);
    }
    int status;
    waitpid(child_pid, &status, 0);
    if (WIFEXITED(status) && WEXITSTATUS(status) == 0) {
        return 0;
    } else {
        copy_errbuf(errmsg, progname);
        return CLIPBOARD_EXEC_FAILURE;
    }
}

#endif
