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
#include <errno.h>
#include <stdbool.h>
#include <signal.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

int set_clipboard (const char* str) {
    const char* wayland_display = getenv("WAYLAND_DISPLAY");
    const char* x11_display = getenv("DISPLAY");

    const char* progname;
    char* const* argv;
    char* const wl_argv[] = { "wl-copy", NULL };
    char* const xclip_argv[] = { "xclip", "-selection", "clipboard", NULL };

    if (wayland_display != NULL && *wayland_display != '\0') {
        progname = "wl-copy";
        argv = wl_argv;
    } else if (x11_display != NULL && *x11_display != '\0') {
        progname = "xclip";
        argv = xclip_argv;
    } else {
        return CLIPBOARD_LINUX_UNSUPPORTED;
    }

    int pipefd[2];
    if (pipe(pipefd) != 0) {
        return FORK_FAILURE;
    }

    pid_t child_pid = fork();
    if (child_pid < 0) {
        close(pipefd[0]);
        close(pipefd[1]);
        return FORK_FAILURE;
    }
    if (child_pid == 0) {
        close(pipefd[1]);
        if (dup2(pipefd[0], STDIN_FILENO) < 0) {
            _exit(CLIPBOARD_EXEC_FAILURE);
        }
        close(pipefd[0]);
        execvp(progname, argv);
        _exit(CLIPBOARD_EXEC_FAILURE);
    }

    close(pipefd[0]);

    struct sigaction old_sa, ign_sa;
    memset(&ign_sa, 0, sizeof ign_sa);
    ign_sa.sa_handler = SIG_IGN;
    sigemptyset(&ign_sa.sa_mask);
    int sigpipe_ignored = (sigaction(SIGPIPE, &ign_sa, &old_sa) == 0);

    size_t len = strlen(str);
    size_t off = 0;
    bool write_failed = false;
    while (off < len) {
        ssize_t n = write(pipefd[1], str + off, len - off);
        if (n < 0) {
            if (errno == EINTR) { continue; }
            write_failed = true;
            break;
        }
        off += (size_t)n;
    }
    close(pipefd[1]);

    if (sigpipe_ignored) {
        sigaction(SIGPIPE, &old_sa, NULL);
    }

    int status;
    while (waitpid(child_pid, &status, 0) < 0) {
        if (errno != EINTR) {
            copy_errbuf(errmsg, progname);
            return CLIPBOARD_EXEC_FAILURE;
        }
    }

    if (write_failed || !WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        copy_errbuf(errmsg, progname);
        return CLIPBOARD_EXEC_FAILURE;
    }

    return 0;
}

#endif
