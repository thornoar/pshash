#include <config_file.h>
#include <error.h>
#include <keys.h>
#include <parse_args.h>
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

#define DUMP_BUFFER_SIZE 4096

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

// Validate every public key in a configuration-file key list. The list is
// copied, so the caller's string is left untouched. An asterisk (`*`) is
// allowed once per key and matches any string; all other characters must be
// valid public-key characters.
static int validate_config_keys (const char* filepath, const char* keys) {
    char keys_copy[CONFIG_KEYS_SIZE];
    size_t len = strlen(keys);
    if (len >= sizeof(keys_copy)) {
        copy_errbuf(errmsg, keys);
        copy_errbuf(erraux, filepath);
        return CONFIG_FILE_LINE_TOO_LONG;
    }
    strcpy(keys_copy, keys);

    char* cur = keys_copy;
    for (;;) {
        char* comma = strchr(cur, ',');
        if (comma != NULL) { *comma = '\0'; }
        char* key = trim(cur);
        if (*key == '\0') {
            copy_errbuf(errmsg, key);
            copy_errbuf(erraux, filepath);
            return CONFIG_FILE_FORMAT_ERROR;
        }

        char* asterisk = strchr(key, '*');
        if (asterisk != NULL && asterisk != strrchr(key, '*')) {
            copy_errbuf(errmsg, key);
            copy_errbuf(erraux, filepath);
            return CONFIG_FILE_DOUBLE_ASTERISK;
        }

        for (char* ptr = key; *ptr != '\0'; ptr++) {
            unsigned char c = (unsigned char)*ptr;
            if (*ptr != '*' && (c >= 128 || strchr(public_chars, *ptr) == NULL)) {
                copy_errbuf(errmsg, key);
                errchar1 = *ptr;
                copy_errbuf(erraux, filepath);
                return CONFIG_FILE_INVALID_PUBKEY_CHAR;
            }
        }

        if (comma == NULL) { break; }
        cur = comma + 1;
    }

    return 0;
}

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
        copy_errbuf(erraux, filepath);
        if (len > 0) line[len - 1] = '\0';
        copy_errbuf(errmsg, line);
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
    if (**args == '\0') {
        *args = "(none)";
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
    *key = trimmed;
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

// Validate the configuration file and print one row per public key.
// This function checks public key validity, but does not check_return the
// validity of the arguments
static int process_config_file (FILE* file, const char* filepath) {
    char line[CONFIG_LINE_SIZE];

    for (;;) {
        char* content = NULL;
        bool has_line;
        check_return(read_config_line(file, filepath, line, sizeof(line), &content, &has_line));
        if (!has_line) { return 0; }

        char* keys = NULL;
        char* args = NULL;
        bool configured;
        check_return(split_config_line(filepath, content, &keys, &args, &configured));
        if (!configured) { continue; }

        check_return(validate_config_keys(filepath, keys));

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
            check_printf(" %s : %s\n", key, args);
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

    check_printf("\n");
    int res = process_config_file(file, filepath);
    if (res != 0) {
        fclose(file);
        return res;
    }
    check_printf("\n");

    fclose(file);
    return 0;
}
