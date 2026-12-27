# OpenBSD installation guide

Similar artixinstall

Differences from Arch/Artix
- mount -t msdos
- doas

## Stack

* Display server: X11 (selected in the host profile)
* Window manager: xmonad
* Menus: dmenu
* Editor: Neovim
* Terminal: st
* File manager: lf
* Dotfile linking: stow
* Keymaps: setxkbmap / XKB

## Pre-installation

OpenBSD installation files are available at the
[OpenBSD download page](https://www.openbsd.org/).
Download the installer image and its SHA256 signature for the desired release
and architecture, then verify the signature before writing the image to media.

```bash
dd if=installNN.img of=/dev/da0 bs=1M conv=sync
```
`installNN.img` includes the file sets

## Guided installation

The installer is designed to install OpenBSD in a very
usable default configuration with a minimum of user intervention,
chose defaults, use ethernet and sets from disc (mounted [no])

## Post install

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
doas pkg_add git bash stow dmenu lf
```

### Disks

Check that the disks are mounted correctly by comparing the /etc/fstab file against the output of the mount(8) and df(1) commands

### Network

Verify that networking works before installing packages or cloning the repository

```sh
ping -c 3 1.1.1.1
ping -c 3 freebsd.org
```

Configure `/etc/hosts`:
```
127.0.0.1   localhost   potato.my.domain
::1 localhost
```

#### Wifi

`/etc/hostname.iwm0`:
```sh
join <ssid> wpakey "<pwd>"
inet autoconf
```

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
useradd -m -s /usr/local/bin/bash alice
passwd alice
```
or `chsh -s /usr/local/bin/bash` if alice created by installer

Add to wheel group
```sh
usermod -G wheel alice
```

Add to `staff` class to prevent out-of-memory when ulimit is in the way
```sh
usermod -L staff alice
```

Then log in as the regular user and verify access:
```sh
doas id
doas cat /etc/master.passwd | grep alice
```

### Configure git

```sh
git config --global user.name $USER
git config --global user.email $USER@gmail.com
```

### Start X

From the TTY:
```sh
startx
```
Starts xclock, xconsole, xterm, and twm

### SSH

Create  
```sh
chmod 700 .ssh
ssh-keygen -t ed25519 -C "$EMAIL" -f $HOME/.ssh/id_ed25519
eval "$(ssh-agent -s)"
ssh-add $HOME/.ssh/id_ed25519
```
or reuse
```sh
doas mkdir -p /mnt/usb
dmesg | tail
doas disklabel sd<x>    # identify dos
doas mount -t msdos /dev/sd<xy> /mnt/usb
cp /mnt/usb/id_ed25519 /mnt/usb/id_ed25519.pub ~/.ssh/
chmod 600 ~/.ssh/id_ed25519
ssh -T git@github.com
```

### Run the BSD setup

```sh
mkdir -p ~/repos
cd ~/repos
git clone git@github.com:holmen1/dotfiles.git
cd ~/repos/dotfiles
```

Check the host profile and GitHub SSH access:
```sh
./install/hosts/scripts/sanity-pre-check.sh
```

Install the host's package list:
```sh
./install/hosts/scripts/install-packages.sh
```

Build and install `st`:
```sh
./install/build/st/build-st.sh
./install/build/st/install-st.sh
```

Link dotfiles:
```sh
./install/hosts/scripts/link_config.sh install/hosts/OpenBSD/$(hostname -s).conf
```

Build and install XMonad:
```sh
./install/build/xmonad/build-xmonad-libs.sh
./install/build/xmonad/build-xmonad.sh
./install/build/xmonad/install-xmonad.sh
```

Link `dmenu-menu` and `xkb-toggle`:
```sh
./install/hosts/scripts/link-system-commands.sh
```

Run `startx`, then from `st` build the keymap (use the profile's `xkb_layout`) and verify:
```sh
cd ~/repos/dotfiles
./install/build/xkb/build-xkb.sh se
./install/hosts/scripts/sanity-check.sh
```

### Touchpad tap-to-click (wsmouse)

In `/etc/wsconsctl.conf`
```bash
mouse.tp.tapping=1,3,0
```
1 finger LC  
2 fingers RC

## Disaster recovery

TODO

### Autologin
TODO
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
doas pkg_delete [-an] <package-name>

# Show package information
pkg_info [-L] <package-name>

# Check consistency of installed packages
doas pkg_check

# Export manually installed packages
pkg_info -mz > pkg.list

### Install packages from list
doas pkg_add -l pkg.list
```

### Build from ports (htop example):
TODO


## SSH server (remote login)

TODO
