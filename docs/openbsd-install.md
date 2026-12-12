# OpenBSD installation guide

Similar artixinstall, using dwm, less features

***Differences*** from Arch/Artix
- mount -t msdos
- doas

## Stack

* Display server: X11 (selected in the host profile)
* Window manager: dwm
* Menus: dmenu
* Editor: Neovim
* Terminal: st
* File manager: lf
* Dotfile linking: stow
* Keymaps: setxkbmap / XKB

## Pre-installation

OpenBSD installation files are available at the [OpenBSD](https://www.openbsd.org/)
download page, or
```bash
curl -O https://cdn.openbsd.org/pub/OpenBSD/8.0/amd64/install80.img
curl -O https://cdn.openbsd.org/pub/OpenBSD/8.0/amd64/SHA256.sig
```

```bash
dd if=installNN.img of=/dev/da0 bs=1M conv=sync
```
`installNN.img` includes the file sets

## Guided installation

The installer is designed to install OpenBSD in a very
usable default configuration with a minimum of user intervention,
chose defaults, use ethernet

otherwise my choice, see the [install log](TODO)

## Post install

### Network

Verify that networking works before installing packages or cloning the repository

```sh
ping -c 3 1.1.1.1
ping -c 3 freebsd.org
```

### Disks

Check that the disks are mounted correctly by comparing the /etc/fstab file against the output of the mount(8) and df(1) commands

### Add user

As root, create /etc/doas.conf with the following policy when members of wheel should administer the system:
```sh
permit nopass :wheel as root
```

Protect and validate the file from the existing root shell:
```sh
chmod 600 /etc/doas.conf
doas -C /etc/doas.conf
```

```sh
useradd -m -s /bin/ksh alice
passwd alice
```
Add to wheel group
```sh
usermod -G wheel alice
```

Then log in as the regular user and verify access:
```sh
doas id
```

The OpenBSD host profile selects the `ksh` Stow package. After linking the
profile, a new ksh login reads `~/.profile` and `~/.kshrc`. On the first
console (`/dev/ttyC0`), it starts X after a countdown; press Ctrl+C to abort.
Other consoles and SSH sessions do not start X automatically. See
[Shell commands](shell.md) for ksh differences.

### Binary Patches and Package Updates 

Confirm the Update Mirror
```sh
doas cat /etc/installurl
```

Apply patches
```sh
doas syspatch
```

Update installed packages
```sh
doas pkg_add -u
```

Install small set of useful tools:
```sh
doas pkg_add git
```

### Run the BSD setup

Clone the repository from the TTY, then run pre-setup before testing X or
starting the full setup.

Clone the repository over HTTPS so the clone itself does not require an SSH
key:

```sh
mkdir -p ~/repos
cd ~/repos
git clone https://github.com/holmen1/dotfiles.git
cd ~/repos/dotfiles
```

Inspect the profile selected by the short hostname:
```sh
hostname -s
cat "install/hosts/FreeBSD/$(hostname -s).conf"
```
Run pre-setup first:
```sh
./install/hosts/scripts/pre-configure-build-install-link.sh
```
Answer **Yes** to install the prepared pre-package list and create the
temporary `.xinitrc`. For a dwm profile, answer **No** to installing GHC early
and building XMonad libraries. Build and install `st` during this step so it is
available for the X test and the final dwm session.

After pre-setup completes, switch the clone's remote to SSH and verify it:
```sh
git remote set-url origin git@github.com:holmen1/dotfiles.git
git ls-remote origin HEAD
```

### Optional early X test

Pre-setup creates a temporary `~/.xinitrc` containing `exec xterm` when
requested, without replacing an existing file. If one already exists, check
its contents before testing.
From the TTY, test X:
```sh
startx -- -keeptty
```
From `xterm`, start a larger `st` for the rest of the setup:
```sh
st -g 160x45+0+0 &
```
Adjust the columns and rows to fit the screen. Keep `xterm` open underneath:
closing it ends the X session. Full setup links the dwm session for the next
X launch.

Then run full setup:

```sh
cd ~/repos/dotfiles
mkdir -p ~/.cache
./install/hosts/scripts/configure-build-install-link.sh
```
Install the package list and, if the profile has one, the foreign-package
list. Link dotfiles, build and install dwm, and link the system commands when
prompted. The custom XKB keymap build needs an active X display and
`~/.cache`; if running from the TTY, skip it and build it later from an X
terminal. The linked `.xinitrc` applies the standard layout on startup.

When full setup finishes, if you ran the early X test, exit `st` and then
`xterm` to return to the TTY. Launch the linked dwm session:
```sh
startx -- -keeptty
```
For troubleshooting, see the [X11 guide](x11.md).

## Disaster recovery

TODO

### Install packages

Restore from pkg list:
```bash
doas pkg_add -l pkglist.txt
```

Build from ports (htop example):
TODO

### Autologin

OpenBSD's `getty` has no autologin option. A custom handler must set up the
controlling terminal and run `/usr/bin/login -f username` as root.
The handler has not yet been implemented or tested.

Once a handler has been tested and installed, edit `/etc/ttys`:

```sh
doas vi /etc/ttys
```

Change the command on the `ttyC0` line to the handler, keeping the terminal type
and flags. Run `doas kill -s HUP 1` to reload; the change takes effect when the
current session ends. Keep another console available for normal login.

See `man ttys`, `man login_tty`, and `man login`.

### Setting Brightness and Volume Keybindings with xbindkeys

TODO confirm
Enable ACPI in
`/boot/loader.conf`
```bash
[...]
acpi_video_load="YES"
```


### Export installed packages
Keeping a list of all explicitly installed packages can be useful to backup a system or quicken the installation of a new one.

**Export manually installed packages:**
```bash
pkg_info -mz > installed-package-stems.txt
```

---

## Package management

### Usage
```bash
# Update all packages
doas pkg_add -u

# Install a new package
doas pkg_add <package-name>

# Search for packages
pkg_info -Q <keyword>

# Remove a package
doas pkg_delete <package-name>

# Remove unused dependencies after removing packages
sudo pkg autoremove

# Clean package cache
sudo pkg clean

# Show package information
pkg info <package-name>

# List installed packages
pkg info

# Check for security advisories
pkg audit -F
```

## SSH server (remote login)

TODO
