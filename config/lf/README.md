# LF

`lf` (as in "list files") is a terminal file manager written in Go with a heavy inspiration from `ranger` file manager

[Wiki](https://github.com/gokcehan/lf/wiki)


## Keymaps

### Default Keymaps
| Command | Description |
|---------|-------------|
| `gg` / `G`   | Go to top/bottom of list    |
| `/`          | Search                      |
| `Enter`      | Open file with default opener|
| `y`          | Yank (copy) file            |
| `p`          | Paste file                  |
| `r`          | Rename file                 |
| `a`          | mkdir                       |
| `q`          | Quit                        |
| `zh`         | Toggle hidden files         |
| `gh`         | cd ~                        |

### Custom Keymaps
| Command      | Description                 |
|--------------|-----------------------------|
| `ze`         | Extract                     |
| `zc`         | Compress with tar and gunzip|
| `zt`         | Move to .trash              |
| `b`          | Make backup .bak            |
| `d`          | Proper (safe) delete        |
| `gt`         | Open terminal               |
| `x`          | Execute file in subshell    |
| `X`          | Execute file in background  |
| ` (backtick) | Result of previous command  |

`:vmaps` list mappings created by the 'vmap' and 'map' command

Text and JSON files use lf's `$EDITOR`, falling back to `vi` if it is unavailable.

`gt` opens `$TERMINAL` with `$SHELL` in the selected directory, or the current
directory when a file is selected. It starts a normal shell, not a login shell.

## Image Preview

Image preview is configured using `feh` as the previewer. The `preview.sh` script handles different file types:
- Image files are displayed using `feh --scale-down`
- Text files show a preview of their content
- Other files show their file type information





