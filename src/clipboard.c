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

// static void report_exec_error (int fd, int error) {
//     (void)write(fd, &error, sizeof(error));
//     _exit(127);
// }

// int set_clipboard (const char* str) {
//     const char* program;
//     char* const wayland_args[] = { "wl-copy", NULL };
//     char* const xorg_args[] = { "xclip", "-selection", "clipboard", NULL };
//     char* const* args;
//     if (str == NULL) { return 1; }
//
//     const char* wayland_display = getenv("WAYLAND_DISPLAY");
//     if (wayland_display != NULL && *wayland_display != '\0') {
//         program = wayland_args[0];
//         args = wayland_args;
//     } else {
//         program = xorg_args[0];
//         args = xorg_args;
//     }
//
//     int input_pipe[2];
//     int exec_pipe[2];
//     if (pipe(input_pipe) != 0) { return 1; }
//     if (pipe(exec_pipe) != 0) {
//         close(input_pipe[0]);
//         close(input_pipe[1]);
//         return 1;
//     }
//     if (fcntl(exec_pipe[1], F_SETFD, FD_CLOEXEC) == -1) {
//         close(input_pipe[0]);
//         close(input_pipe[1]);
//         close(exec_pipe[0]);
//         close(exec_pipe[1]);
//         return 1;
//     }
//
//     pid_t child = fork();
//     if (child == -1) {
//         close(input_pipe[0]);
//         close(input_pipe[1]);
//         close(exec_pipe[0]);
//         close(exec_pipe[1]);
//         return 1;
//     }
//     if (child == 0) {
//         close(input_pipe[1]);
//         close(exec_pipe[0]);
//         if (dup2(input_pipe[0], STDIN_FILENO) == -1) {
//             report_exec_error(exec_pipe[1], errno);
//         }
//         close(input_pipe[0]);
//         execvp(program, args);
//         report_exec_error(exec_pipe[1], errno);
//     }
//
//     close(input_pipe[0]);
//     close(exec_pipe[1]);
//
//     int exec_error = 0;
//     size_t exec_error_bytes = 0;
//     while (exec_error_bytes < sizeof(exec_error)) {
//         ssize_t count = read(exec_pipe[0],
//             (char*)&exec_error + exec_error_bytes,
//             sizeof(exec_error) - exec_error_bytes);
//         if (count == 0) { break; }
//         if (count == -1) {
//             if (errno == EINTR) { continue; }
//             exec_error_bytes = sizeof(exec_error);
//             break;
//         }
//         exec_error_bytes += (size_t)count;
//     }
//     close(exec_pipe[0]);
//
//     int result = 0;
//     if (exec_error_bytes != 0) {
//         close(input_pipe[1]);
//         if (exec_error == ENOENT) {
//             copy_errbuf(errmsg, program);
//             result = CLIPBOARD_PROGRAM_NOT_FOUND;
//         } else {
//             result = 1;
//         }
//     } else {
//         void (*old_sigpipe)(int) = signal(SIGPIPE, SIG_IGN);
//         if (old_sigpipe == SIG_ERR) {
//             result = 1;
//         } else {
//             size_t length = strlen(str);
//             size_t written = 0;
//             while (written < length) {
//                 ssize_t count = write(input_pipe[1], str + written, length - written);
//                 if (count == -1) {
//                     if (errno == EINTR) { continue; }
//                     result = 1;
//                     break;
//                 }
//                 if (count == 0) {
//                     result = 1;
//                     break;
//                 }
//                 written += (size_t)count;
//             }
//             if (signal(SIGPIPE, old_sigpipe) == SIG_ERR) { result = 1; }
//         }
//         close(input_pipe[1]);
//     }
//
//     int status;
//     while (waitpid(child, &status, 0) == -1) {
//         if (errno != EINTR) { return 1; }
//     }
//     if (exec_error_bytes == 0 && (!WIFEXITED(status) || WEXITSTATUS(status) != 0)) {
//         result = 1;
//     }
//     return result;
// }
#endif
