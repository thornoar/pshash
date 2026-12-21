#ifndef _CLIPBOARD_H
#define _CLIPBOARD_H

// Set the system clipboard content to `str` by calling `exec`
// with a program depending on the platform and window system.
// On Wayland, `wl-copy` is used.
// On Xorg, `xclip` is used.
// On Windows, `clip.exe` is used.
// An error code is returned if the program is not found.
int set_clipboard (const char* str);

#endif
