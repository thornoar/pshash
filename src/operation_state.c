#include <operation_state.h>
#include <utils.h>

#define FLAG_OPT_COUNT 5

// Input/output buffers

char args[MAX_POS_ARG_LEN][MAX_ARG_LEN+1] = {};
num_t num_args = 0;
const num_t arg_count[20] =
    {2, 2, 0, 0, 0, 0, 1, 0, 1, 1, 1, 1, 1, 3, 3, 1, 1, 2, 2, 1};

char output_buffer[OUTPUT_MAX_LEN];

// State initial values

const configuration* config = long_config;
operation_mode mode = GEN_PASSWORD;
char* config_filepath = NULL;
unsigned long patch = 0;
bool clip_opt = false;
bool show_opt = false;
bool plain_opt = false;
bool repeat_opt = false;
bool pure_opt = false;
bool modified[STATE_VARS_COUNT] = {1};

// Saving/restoring state

const configuration* config_backup;
operation_mode mode_backup;
char* config_filepath_backup;
unsigned long patch_backup;
bool flag_backup[FLAG_OPT_COUNT + STATE_VARS_COUNT];

void save_state () {
    config_backup = config;
    mode_backup = mode;
    config_filepath_backup = config_filepath;
    patch_backup = patch;
    flag_backup[0] = clip_opt;
    flag_backup[1] = show_opt;
    flag_backup[2] = plain_opt;
    flag_backup[3] = repeat_opt;
    flag_backup[4] = pure_opt;
    for (int i = 0; i < STATE_VARS_COUNT; i++) {
        flag_backup[FLAG_OPT_COUNT+i] = modified[i];
    }
}

void restore_state () {
    config = config_backup;
    mode = mode_backup;
    config_filepath = config_filepath_backup;
    patch = patch_backup;
    clip_opt = flag_backup[0];
    show_opt = flag_backup[1];
    plain_opt = flag_backup[2];
    repeat_opt = flag_backup[3];
    pure_opt = flag_backup[4];
    for (int i = 0; i < STATE_VARS_COUNT; i++) {
        modified[i] = flag_backup[FLAG_OPT_COUNT+i];
    }
}

// Constants

const char* help_msg =
"Usage: pshash [ --help | --version | --inspect | --loop | --stats ]\n"
"              [ --gen-key | --gen-spell | --gen-num | --gen-mod ]\n"
"              [ --select | --unselect ]\n"
"              [ --parse-string | --gen-string ]\n"
"              [ --blake2 | --enc-num | --dec-num ]\n"
"              [ --encrypt | --decrypt ]\n"
"              [ --gen-password | --get-public ]\n"
"              [ --(no-)ask-repeat | --(no-)show | --(no-)plain ]\n"
"              [ --(no-)pure | --(no-)clip ]\n"
"              [ -k|n|f|p ARG ]\n"
"              [ ..ARGS ]\n"
"\n"
"The number of positional ARGS depends on the mode of operation.\n"
"Without any flags, two arguments are expected, the public key and\n"
"secret key, where\n"
"  public key       represents a string identifier of the website or\n"
"                   service for which a password is needed. Examples\n"
"                   of public keys: `google`, `steam`, `spotify`.\n"
"\n"
"  secret key       represents a large number, typically between\n"
"                   0 and 10^42. This number is used to produce the\n"
"                   password.\n"
"\n"
"The password can include the following categories of characters:\n"
"  * lower-case English letters;\n"
"  * upper-case English letters;\n"
"  * special characters from the list \"=!*@?$%#&-+^\"; and\n"
"  * decimal digits.\n"
"Unicode is not supported. `pshash` only works with ASCII characters.\n"
"\n"
"The secret key can be given in two formats:\n"
"  * numeric: a simple integer literal in base 10.\n"
"  * mnemonic: since remembering ~42 unrelated digits is quite hard\n"
"    for a human to do reliably, `pshash` specifies 256 common English\n"
"    2-letter combinations (digrams). The user may enter a sequence\n"
"    of these digrams, which will be interpreted as a number in base\n"
"    256. Spaces are allowed and ignored. Such a sequence looks like\n"
"    an arcane spell, so we call it a `mnemonic incantation`.\n"
"\n"
"Regardless of the mode of operation, any positional argument may be\n"
"omitted from the command line, in which case `pshash` will prompt\n"
"for it via standard input. In particular, secret keys should never be\n"
"provided on the command line.\n"
"\n"
"Long options (starting with `--`) require no arguments. They specify\n"
"either a mode of operation, or a switch."
"\n"
"Available modes of operation:\n"
"  --help           Show this help message and exit.\n"
"\n"
"  --version        Print the current version of `pshash` and exit.\n"
"\n"
"  --inspect        Print the contents of a configuration file.\n"
"                   (this option does not support --clip)\n"
"\n"
"  --loop           Pre-supply the secret key and enter a loop where\n"
"                   different arguments can be entered. This\n"
"                   mode accepts one argument -- the secret key.\n"
"\n"
"  --stats          Print stistics for the current source\n"
"                   configuration, e.g. its letter distribution, the\n"
"                   range of the secret key, and the maximum relevant\n"
"                   length of the public key.\n"
"\n"
"  --gen-key        Generate and print a random secret key in the\n"
"                   range corresponding to the currently used source\n"
"                   configuration. The key is printed both in numeric\n"
"                   and mnemonic format, unless the --plain option is\n"
"                   used.\n"
"\n"
"  --gen-spell      Generate a mnemonic incantation from a secret key.\n"
"                   This mode accepts one argument -- the secret key,\n"
"                   which may be given in numeric or mnemonic form\n"
"                   (in the latter case, the program will return the\n"
"                   same incantation).\n"
"\n"
"  --gen-num        Print the numeric value of a secret key. This mode\n"
"                   accepts one argument -- the secret key, which may\n"
"                   be given in numeric or mnemonic form.\n"
"\n"
"  --gen-mod        Reduce a secret key modulo the range of the\n"
"                   currently used source configuration. Both the\n"
"                   numeric and mnemonic forms of the reduced key are\n"
"                   printed. This mode accepts one argument -- the\n"
"                   secret key, which may be given in numeric or\n"
"                   mnemonic form.\n"
"\n"
"  --select         Select a password from the currently used source\n"
"                   configuration, based on a key. This mode accepts\n"
"                   one argument -- the key. It should NOT be used to\n"
"                   produce passwords from the user's secret key,\n"
"                   because the key will be traceable from the\n"
"                   password.\n"
"\n"
"  --unselect       The inverse of --select: retrieve the key that\n"
"                   would produce a given password. This mode accepts\n"
"                   one argument: the final password. The relevant\n"
"                   source configuration is inferred from the\n"
"                   password.\n"
"\n"
"  --parse-string   Print the numeric value of a public key. This mode\n"
"                   accepts one argument -- the public key.\n"
"\n"
"  --get-string     Convert a numeric public key to its string\n"
"                   representation. This mode accepts one argument --\n"
"                   the numeric public key.\n"
"\n"
"  --blake2         Print the BLAKE2b hash of a given string\n"
"                   (excluding the null terminator). This mode accepts\n"
"                   one argument -- the string to hash, and prints the\n"
"                   hash in base64 encoding.\n"
"\n"
"  --enc-num        Encrypt a number with the user's secret key. This\n"
"                   mode accepts two argeuments:\n"
"                   * the plaintext number to encrypt, which will be\n"
"                     reduced modulo the range of the current source\n"
"                     configuration; and\n"
"                   * the secret key, which will also be reduced\n"
"                     modulo the range of the current source\n"
"                     configuration.\n"
"                   The output number will be printed in both numeric\n"
"                   and mnemonic forms, unless the --plain option is\n"
"                   passed.\n"
"\n"
"  --dec-num        The inverse of --enc-num: decrypt a number with\n"
"                   the user's secret key. Same input and output rules\n"
"                   apply.\n"
"\n"
"  --encrypt        Encrypt a file with the user's secret key. This\n"
"                   mode accepts three arguments:\n"
"                   * the input filename containing the plaintext;\n"
"                   * the output filename where the ciphertext is to\n"
"                     be written; and\n"
"                   * the secret key.\n"
"                   If the input filenam is `stdin`, the plaintext is\n"
"                   read from standard input. If the output filename\n"
"                   is `stdout`, the ciphertext is written to standard\n"
"                   output.\n"
"\n"
"  --decrypt        The inverse of --encrypt: decrypt a file with the\n"
"                   user's secret key. Same input/output rules apply.\n"
"\n"
"  --gen-password   Generate a password with a public key and the\n"
"                   user's secret key. This mode accepts two\n"
"                   arguments:\n"
"                   * the public keystring which will be converted to\n"
"                     a number and reduced modulo the current source\n"
"                     configuration; and\n"
"                   * the secret key (in either numeric or mnemonic\n"
"                     form), which will also be reduced modulo the\n"
"                     current source configuration.\n"
"                   The output is the password resulting from these\n"
"                   inputs.\n"
"\n"
"  --get-public     The inverse of --gen-password: retrieve the public\n"
"                   key from the user's secret key and the final\n"
"                   password. This mode accepts two arguments:\n"
"                   * the final password string; and\n"
"                   * the secret key.\n"
"                   The relevant source configuration is inferred from\n"
"                   the password, and the secret key is reduced modulo\n"
"                   this configuration.\n"
"\n"
"Apart from options that specify operation modes, `pshash` supports\n"
"a number of 'switch' options which modify behavior. For each such\n"
"option, the `no-` prefix can be prepended to negate it.\n"
"\n"
"Available switches:\n"
"  --ask-repeat     Ask the user to repeat any input,  and loop until\n"
"                   both input strings coincide. Useful to ensure the\n"
"                   absence of typos in a secret key that is concealed\n"
"                   when the user types it in.\n"
"\n"
"  --show           Do not conceal typed input. This is automatically\n"
"                   enabled for non-sensitive inputs such as public\n"
"                   keys.\n"
"\n"
"  --plain          Omit auxiliary and decorative output such as\n"
"                   prompts and indentation. Useful when the output is\n"
"                   to be consumed by another program. When this\n"
"                   switch is on, the --gen-key, --enc-num and\n"
"                   --dec-num modes output keys in numeric form only,\n"
"                   omitting the mnemonic form.\n"
"\n"
"  --pure           Ignore configuration files. With this switch on,\n"
"                   `pshash` reads no external state and is thus\n"
"                   reproducible on different machines and in\n"
"                   different environments.\n"
"\n"
"  --clip           Send output to the system clipboard instead of\n"
"                   standard output. This option invokes different\n"
"                   programs based on the host platform, and is thus\n"
"                   disabled under --pure. On Linux, it calls\n"
"                   `wl-copy`. On Windows, it calls `clip.exe`.\n"
"\n"
"Short options (of the form `-{character}`) require an argument to\n"
"follow them, and they provide additional inputs to the program.\n"
"\n"
"Available short options:\n"
"  -k KEYWORD       Specify the source configuration. KEYWORD can be\n"
"                   one of the following:\n"
"                   * max (26 upper, 26 lower, 12 special, 10 digits)\n"
"                   * long (8 upper, 8 lower, 5 special, 4 digits)\n"
"                   * medium (5 symbols of each type above)\n"
"                   * short (4 symbols of each type)\n"
"                   * anlong (7 upper case, 7 lower case, 7 digits)\n"
"                   * anshort (4 upper case, 4 lower case, 4 digits)\n"
"                   * pin (4-digit pin code)\n"
"                   * mediumpin (6-digit pin code)\n"
"                   * longpin (8-digit pin code)\n"
"                   The default is `long`.\n"
"\n"
"  -n L,U,S,D       Specify how many [L]ower case, [U]pper case,\n"
"                   [S]pecial characters, and [D]igits should be used.\n"
"                   The format is four non-negative integers separated\n"
"                   by commas.\n"
"\n"
"  -f PATH          Read the configuration file from PATH. If\n"
"                   neither this nor the `--pure` option is set, the\n"
"                   program will try reading the following files:\n"
"                   * ./pshash.conf\n"
"                   * ./.pshash.conf\n"
"                   * ~/.config/pshash/pshash.conf\n"
"                   * ~/.pshash.conf\n"
"                   * /etc/pshash/pshash.conf\n"
"                   * C:\\pshash.conf\n"
"\n"
"                   Each line of the file should follow the format\n"
"                     PUBLIC_1, PUBLIC_2, ... PUBLIC_N : ARGS\n"
"                   (a syntax error will be reported for incorrect\n"
"                   lines)\n"
"\n"
"                   The `*` character will match any string, and it can\n"
"                   only be used once in a public key.\n"
"\n"
"                   Any line starting with `#` is treated as a comment\n"
"                   and ignored."
"\n"
"                   The arguments given in the configuration file\n"
"                   supersede those given on the command line.\n"
"\n"
"  -p N             Shift (patch) the user's secret key before using\n"
"                   it. This option exists to enable users to produce\n"
"                   different passwords with the same public-secret\n"
"                   keypair. It has effect on the --gen-password,\n"
"                   --get-public, --enc-num, and --dec-num operation\n"
"                   modes.\n";

const char* version_str = "1.0.0";

const char* default_config_files[6] = {
    "./pshash.conf",
    "./.pshash.conf",
    "~/.config/pshash/pshash.conf",
    "~/.pshash.conf",
    "/etc/pshash/pshash.conf",
    "C:\\pshash.conf"
};

bool supports_secret () {
    switch (mode) {
        case GEN_PASSWORD:
        case GET_PUBLIC:
        case GEN_MOD:
        case ENCRYPT_NUMBER:
        case DECRYPT_NUMBER:
        case ENCRYPT:
        case DECRYPT:
            return true;
        case PRINT_HELP:
        case PRINT_VERSION:
        case PRINT_STATS:
        case PRINT_CONFIG:
        case ENTER_LOOP:
        case GEN_KEY:
        case GEN_SPELL:
        case GEN_NUM:
        case PARSE_STRING:
        case GEN_STRING:
        case SELECT:
        case UNSELECT:
        case BLAKE2_HASH:
            return false;
    }

    return false;
}
