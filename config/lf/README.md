# LF

`lf` (as in "list files") is a terminal file manager written in Go with a heavy inspiration from `ranger` file manager

[Wiki](https://github.com/gokcehan/lf/wiki)


## Keymaps

<!-- BEGIN dmenu lf -->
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

Text, JSON, and shell script files use lf's `$EDITOR`, falling back to `vi` if
it is unavailable. lf waits for the editor to exit before accepting more input.

`gt` opens `$TERMINAL` with `$SHELL` in the selected directory, or the current
directory when a file is selected. It starts a normal shell, not a login shell.
<!-- END dmenu lf -->

## Image Preview

The `preview.sh` script handles different file types:
- Images use `kitten icat` or `viu` when available, otherwise file information
  is shown. Opening an image uses `feh --scale-down`.
- Text and shell scripts show a preview of their content
- Other files show their file type information





