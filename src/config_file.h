#ifndef _CONFIG_FILE_H
#define _CONFIG_FILE_H

// Return `config_filepath` if set, otherwise the first existing default
// configuration file with a leading `~` expanded to the user's home directory.
// The returned pointer may refer to a static buffer.
char* find_config_file (void);

// Print the contents of a configuration file. It is assumed that said
// file exists, however it may not be valid.
int print_config_file (char* filepath);

#endif
