#include <config_file.h>
#include <error.h>
#include <utils.h>
#include <operation_state.h>
#include <pwd.h>
#include <errno.h>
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

#define CONFIG_LINE_SIZE (MAX_ARG_LEN * MAX_TOTAL_ARG_COUNT + 2)
#define DUMP_BUFFER_SIZE 4096

// Read the next line into `line` and return a pointer to its trimmed content.
// Sets `has_line` to false at end of file. Returns an error code on failure.
static int read_config_line (
    FILE* file,
    const char* filepath,
    char* line,
    size_t size,
    char** content,
    bool* has_line
) {
    *has_line = false;
    if (fgets(line, size, file) == NULL) {
        if (ferror(file)) {
            copy_errbuf(errmsg, filepath);
            return CONFIG_FILE_READ_FAILURE;
        }
        return 0;
    }

    size_t len = strlen(line);
    if (len > 0 && line[len - 1] == '\n') {
        line[len - 1] = '\0';
    } else if (!feof(file)) {
        copy_errbuf(errmsg, filepath);
        line[len - 1] = '\0';
        copy_errbuf(erraux, line);
        return CONFIG_FILE_LINE_TOO_LONG;
    }

    *content = trim(line);
    *has_line = true;
    return 0;
}

// Split a non-comment line into its public-key list and argument string. Sets
// `configured` to false for blank/comment lines. Returns an error code if the
// line is malformed.
static int split_config_line (
    const char* filepath,
    char* content,
    char** keys,
    char** args,
    bool* configured
) {
    *configured = false;
    if (*content == '\0' || *content == '#') { return 0; }

    char* colon = strchr(content, ':');
    if (colon == NULL) {
        copy_errbuf(errmsg, content);
        copy_errbuf(erraux, filepath);
        return CONFIG_FILE_FORMAT_ERROR;
    }
    *colon = '\0';

    *keys = trim(content);
    *args = trim(colon + 1);
    if (**keys == '\0') {
        copy_errbuf(errmsg, content);
        copy_errbuf(erraux, filepath);
        return CONFIG_FILE_FORMAT_ERROR;
    }
    *configured = true;
    return 0;
}

// Retrieve the next public key from a comma-separated list. The list is
// modified in place. Returns false when the list is exhausted or malformed.
static bool next_config_key (char** cursor, char** key) {
    char* cur = *cursor;
    if (cur == NULL) { return false; }

    char* comma = strchr(cur, ',');
    if (comma != NULL) {
        *comma = '\0';
        *cursor = comma + 1;
    } else {
        *cursor = NULL;
    }

    char* trimmed = trim(cur);
    if (*trimmed == '\0') { return false; }
    *key = (!strcmp(trimmed, "+all")) ? "*" : trimmed;
    return true;
}

// Dump the file byte for byte, as requested by `--plain`.
static int dump_config_file (FILE* file, const char* filepath) {
    char buf[DUMP_BUFFER_SIZE];
    size_t count;
    while ((count = fread(buf, 1, sizeof(buf), file)) > 0) {
        if (fwrite(buf, 1, count, stdout) != count) { return PRINT_FAILURE; }
    }

    if (ferror(file)) {
        copy_errbuf(errmsg, filepath);
        return CONFIG_FILE_READ_FAILURE;
    }
    if (fflush(stdout) == EOF) { return PRINT_FAILURE; }
    return 0;
}

static int print_repeat (char c, size_t count) {
    while (count-- > 0) {
        if (putchar(c) == EOF) { return PRINT_FAILURE; }
    }
    return 0;
}

static int print_config_header (size_t width) {
    check_printf("\n %-*s | arguments\n ", (int)width, "public key");

    check(print_repeat('-', width+1), NULL);
    if (putchar('+') == EOF) { return PRINT_FAILURE; }
    check(print_repeat('-', 20), NULL);
    check_printf("\n");

    return 0;
}

// Either measure the widest public key (`print_rows == false`) or print one
// table row per public key (`print_rows == true`).
static int process_config_file (
    FILE* file,
    const char* filepath,
    size_t* width,
    bool print_rows
) {
    char line[CONFIG_LINE_SIZE];

    for (;;) {
        char* content = NULL;
        bool has_line;
        int res = read_config_line(file, filepath, line, sizeof(line), &content, &has_line);
        if (res != 0) { return res; }
        if (!has_line) { return 0; }

        char* keys = NULL;
        char* args = NULL;
        bool configured;
        res = split_config_line(filepath, content, &keys, &args, &configured);
        if (res != 0) {
            copy_errbuf(errmsg, line);
            return res;
        }
        if (!configured) { continue; }

        // Work on a copy so the original line stays intact for error messages.
        char keys_copy[CONFIG_LINE_SIZE];
        strcpy(keys_copy, keys);

        char* cursor = keys_copy;
        while (cursor != NULL) {
            char* key;
            if (!next_config_key(&cursor, &key)) {
                copy_errbuf(errmsg, line);
                copy_errbuf(erraux, filepath);
                return CONFIG_FILE_FORMAT_ERROR;
            }

            if (print_rows) {
                check_printf(" %-*s | %s\n", (int)*width, key, args);
            } else {
                size_t len = strlen(key);
                if (len > *width) { *width = len; }
            }
        }
    }
}

int print_config_file (char* filepath) {
    FILE* file = fopen(filepath, "r");
    if (file == NULL) {
        copy_errbuf(errmsg, filepath);
        copy_errbuf(erraux, strerror(errno));
        return CONFIG_FILE_OPEN_FAILURE;
    }

    if (plain_opt) {
        int res = dump_config_file(file, filepath);
        fclose(file);
        return res;
    }

    size_t width = 10; // Width of the `public key` header.
    int res = process_config_file(file, filepath, &width, false);
    if (res != 0) {
        fclose(file);
        return res;
    }

    if (fseek(file, 0, SEEK_SET) != 0) {
        copy_errbuf(errmsg, filepath);
        fclose(file);
        return CONFIG_FILE_READ_FAILURE;
    }
    clearerr(file);

    res = print_config_header(width);
    if (res != 0) {
        fclose(file);
        return res;
    }

    res = process_config_file(file, filepath, &width, true);
    if (res != 0) {
        fclose(file);
        return res;
    }
    check_printf("\n");

    fclose(file);
    return 0;
}
