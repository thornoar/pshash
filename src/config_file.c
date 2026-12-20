#include <config_file.h>
#include <parse_args.h>
#include <pwd.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <stdio.h>
#include <unistd.h>

#ifndef PATH_MAX
#define PATH_MAX 4096
#endif

static char resolved_config_path[PATH_MAX];

// Expand a leading `~` to the current user's home directory. The result is
// written to `to`; returns false if the path is too long or home is unknown.
static bool resolve_config_path (const char* path, char* to, size_t size) {
    if (path[0] != '~') {
        int written = snprintf(to, size, "%s", path);
        return written >= 0 && (size_t)written < size;
    }

    const char* home = getenv("HOME");
    if (home == NULL || *home == '\0') {
        struct passwd* pw = getpwuid(getuid());
        if (pw != NULL) { home = pw->pw_dir; }
    }
    if (home == NULL || *home == '\0') { return false; }

    const char* rest = path + 1;
    if (*rest == '/') { rest++; }

    int written;
    if (*rest == '\0') {
        written = snprintf(to, size, "%s", home);
    } else {
        size_t home_len = strlen(home);
        const char* sep = (home_len > 0 && home[home_len - 1] == '/') ? "" : "/";
        written = snprintf(to, size, "%s%s%s", home, sep, rest);
    }
    return written >= 0 && (size_t)written < size;
}

char* find_config_file (void) {
    if (config_filepath != NULL) { return config_filepath; }

    for (size_t i = 0; i < sizeof(default_config_files) / sizeof(default_config_files[0]); i++) {
        if (!resolve_config_path(default_config_files[i], resolved_config_path, sizeof(resolved_config_path))) {
            continue;
        }
        struct stat st;
        if (stat(resolved_config_path, &st) == 0 && S_ISREG(st.st_mode)) {
            return resolved_config_path;
        }
    }

    return NULL;
}
