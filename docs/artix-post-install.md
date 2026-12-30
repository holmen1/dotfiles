# Artix post-install guide

Post-install setup, Artix-specific notes, and package-management reference for
the [base installation guide](artix-install.md).

## Post-installation

### Sudo without password

Edit sudoers using `EDITOR=vim visudo` and enable:
```conf
%wheel ALL=(ALL:ALL) NOPASSWD: ALL
```
If `/etc/sudoers.d/00_user` contains `user ALL=(ALL) ALL`, it can override
the group policy. Remove that file if wheel-based NOPASSWD is intended

### Add user

```
useradd -m -G wheel,video <username>
#passwd <username>
```
video [maybe] needed to run `xbacklight` [TODO]

Verify membership with `groups`

### Wireless Network Configuration

Install `iwd`, D-Bus, and network support packages, then enable them at boot:
```
pacman -S iwd iwd-openrc dbus-openrc openresolv
rc-update add dbus default
rc-update add iwd default
```
`iwd` handles WiFi association and IP assignment (DHCP). `openresolv` provides `resolvconf` for automatic DNS updates.

Create `/etc/iwd/main.conf` to enable IP assignment and DNS integration:
```
mkdir -p /etc/iwd
```
```ini
# /etc/iwd/main.conf
[General]
EnableNetworkConfiguration=true

[Network]
NameResolvingService=resolvconf
```
Without `EnableNetworkConfiguration=true`, `iwd` associates to WiFi but never assigns an IP address — the most common post-install networking failure.

#### Resolve nameserver

If `/etc/resolv.conf` empty, add:
```
nameserver 8.8.8.8 # Primary DNS
nameserver 1.1.1.1
```
`chmod 444` so not overwritten, `chmod 644` if need edit 

#### Prevent `dhcpcd` from interfering with `wlan0`

```
echo "denyinterfaces wlan*" >> /etc/dhcpcd.conf
```
(iwd manages WiFi DHCP itself)

> You need a working network connection before running the post-install script.
> Keep ethernet connected until WiFi is configured and verified.

Log in as `$USER`.

### Connect to WiFi

`iwd` and `dbus` should be running
```
iwctl device list
iwctl station wlan0 scan
iwctl station wlan0 get-networks
iwctl --passphrase PSK station wlan0 connect YOUR_SSID
```

If `iwd` is not running, start it first:
```
sudo rc-service dbus start
sudo rc-service iwd start
```

Verify:
```
ip addr show wlan0        # should show inet address
ping -c 3 1.1.1.1         # tests IP routing
ping -c 3 artixlinux.org  # tests DNS
```
Recheck if `/etc/resolv.conf` empty

The original setup used `chmod 444 /etc/resolv.conf` to prevent overwrites
(`chmod 644` to edit again).

### User and privilege setup

To add supplementary groups:
```sh
sudo usermod -aG input "$USER"
```

Deleting user's password with `passwd -d username` permits passwordless
login

#### Autologin

For Artix, set the following in `/etc/conf.d/agetty.tty1`:

```conf
agetty_options="-a yourusername"
```

For an Arch systemd installation, the equivalent getty override is:

```conf
ExecStart=-/usr/bin/agetty --noreset --autologin yourusername --noclear - ${TERM}
```
---

### Clone dotfiles

#### Configure Git and SSH

```sh
git config --global user.name "$git_username"
git config --global user.email "$git_email"
ssh-keygen -t ed25519 -C "$git_email" -f ~/.ssh/id_ed25519 -N ""
eval "$(ssh-agent -s)"
ssh-add ~/.ssh/id_ed25519
chmod 600 ~/.ssh/id_ed25519
```

Add the public key to GitHub. Alternatively, reuse an existing key as below.

#### Switch to SSH (reusing existing key)

Copy your existing private key to the new machine, then:
```
chmod 700 ~/.ssh
chmod 600 ~/.ssh/id_ed25519
```

Verify the key works with GitHub:
```
ssh -T git@github.com
```
#### Clone
```
mkdir repos
cd repos
git clone git@github.com:holmen1/dotfiles.git
```
Verify:
```
git remote -v
```

For an HTTPS clone instead:

```sh
mkdir -p ~/repos && cd ~/repos
git clone https://github.com/holmen1/dotfiles.git
```

### Install

Some need to built from source

#### 0. Synchronizes the repository databases and updates the system's packages

```bash
pacman -Syu
```

#### Install X server

```
sudo pacman -S xorg-server
```
and X stuff
```
sudo pacman -S  noto-fonts xf86-video-<amd|intel>gpu xorg-xev xorg-xinit xterm
```
Choose the appropriate video driver for the machine!

Verify by creating a minimal `.xinitrc`
```bash
echo "exec xterm" > ~/.xinitrc
```
then
```bash
startx
```
a terminal should open, may need be pointed to to activate, `pkill x` to close

##### Troubleshooting

```bash
less ~/.local/share/xorg/Xorg.0.log
```
Also see the [X11 guide](x11.md).


#### Build dependencies

Check the host profile and GitHub SSH access:
```sh
cd ~/repos/dotfiles
./install/hosts/scripts/sanity-pre-check.sh
```

Install the host's package pre-list:
```sh
./install/hosts/scripts/install-packages.sh --pre
```

Build and install `st`:
```sh
./install/build/st/build-st.sh
./install/build/st/install-st.sh
```

Install GHC (use the profile's `ghc_version`), then build and install XMonad.
```sh
./install/build/ghc/build-ghc.sh <ghc_version>
./install/build/xmonad/build-xmonad-libs.sh
```

### Link and build the desktop

Run `startx`, then from `st` link dotfiles, build and install wm etc:
```sh
./install/hosts/scripts/configure-build-install-link.sh
```

## Package management

Artix has its own set of official repositories which must take precedence over any other 3rd party ones

See the [x1 host profile](../install/hosts/Linux/x1.conf) for an example.

All Arch repositories are disabled by default.
To enable them install artix-archlinux-support from the galaxy repository,
and enable repos in `/etc/pacman.conf`:
```bash
[extra]
Include = /etc/pacman.d/mirrorlist-arch
```

### Package lists

Per-host package lists are stored in
[`install/hosts/Linux/packages/`](../install/hosts/Linux/packages/), separate
from the [host profiles](../install/hosts/Linux/).

### Export installed packages

```sh
~/.scripts/export-packages.sh
```

## Artix-specific notes

### Artix vs Arch tooling

- No guided installer (no `archinstall` equivalent) — manual `basestrap`.
- `basestrap` instead of `pacstrap`, `fstabgen` instead of `genfstab`,
  `artix-chroot` instead of `arch-chroot`.
- Set hostname in **both** `/etc/hostname` and `/etc/conf.d/hostname`
  (OpenRC needs the latter).
- Init is OpenRC — replace systemd service packages with `-openrc` variants

### ISO rescue path (if the boot path fails)

Boot from the Artix ISO, then:

```sh
cryptsetup open /dev/nvme0n1p2 cryptlvm
vgchange -ay lvmSystem
mount /dev/lvmSystem/volRoot /mnt
mount /dev/nvme0n1p1 /mnt/boot
fstabgen -U /mnt > /mnt/etc/fstab
artix-chroot /mnt /bin/bash
mkinitcpio -p linux-hardened
grub-install --target=x86_64-efi --efi-directory=/boot --bootloader-id=grub
grub-mkconfig -o /boot/grub/grub.cfg
exit
umount -R /mnt
reboot
```

Adjust device names to the actual layout (`cryptsetup luksOpen` on newer
versions).

### Package strategy

- Start with just enough to get an X server running (`xorg-server`,
  `xorg-xinit`, and `xterm` for `besk`).
- Verify `startx` launches xterm before installing the full per-host
  post-package list (e.g. `install/hosts/Linux/packages/gadsden-post.list`).
- XLibre-specific issues:
  [install/build/xlibre/README.md](../install/build/xlibre/README.md).

### Package queries

Search the synchronized package databases:

```sh
pacman -Ss string1 string2
```

List explicitly installed packages that are not dependencies:

```sh
pacman -Qet
```

View a package's dependency tree:

```sh
pactree package_name
```

List packages from a repository with `paclist`:

```sh
paclist extra
```

### Remove packages

Remove a package and dependencies not required by other installed packages:

```sh
sudo pacman -Rs package_name
```

Add `-n` (`--nosave`) to avoid saving changed configuration files as
`.pacsave` files.

### Downgrade packages

To downgrade from the local cache, find the package file and install that exact
version:

```sh
ls /var/cache/pacman/pkg | grep '^package-name-'
sudo pacman -U /var/cache/pacman/pkg/package-name-<version>-<arch>.pkg.tar.zst
```

If the version is no longer cached, download the package file and install it:

```sh
sudo pacman -U ./package-name-<version>-<arch>.pkg.tar.zst
```

Check the installed version with `pacman -Q package-name`. Keep a cached
package file if you may need it again; locally built packages can be
downgraded with `pacman -U` in the same way.

## Audio (ALSA)

Install `alsa-utils` and, if needed, `sof-firmware`:

```sh
sudo pacman -S alsa-utils
```

Diagnose with `aplay -l`, `lspci -nnk | grep -A3 -i audio`, and
`dmesg | grep -iE 'sof|snd|hda|audio|codec'`. If the analog card is not card
0, set its number in `~/.asoundrc` or `/etc/asound.conf`:

```conf
defaults.pcm.card X
defaults.ctl.card X
```

Disable Auto-Mute and unmute channels in `alsamixer -c X` if needed. For
missing Intel SOF firmware, install `sof-firmware` and `alsa-ucm-conf`.
Other useful commands:

```sh
amixer -c X
speaker-test -c 2
speaker-test -D hw:X,0 -c 2
sudo alsactl store
```

## Docker (Artix/OpenRC)

```sh
sudo pacman -S docker docker-openrc
sudo rc-update add docker default
sudo rc-service docker start
docker info
sudo usermod -aG docker "$USER"
```

After the group change takes effect, a smoke test is:

```sh
docker run -it --rm artixlinux/artixlinux:base /bin/bash -c "echo hello world"
```

## SSH server (remote login)

```sh
sudo pacman -S openssh openssh-openrc
sudo rc-update add sshd default
sudo rc-service sshd start
sudo rc-service sshd status
sudo grep sshd /var/log/auth.log
```

On Arch with systemd instead, install `openssh`, then use
`sudo systemctl enable sshd && sudo systemctl start sshd`;
check `systemctl status sshd` and `journalctl -u sshd`.

If using UFW, install it, allow SSH before enabling it, then check its status:

```sh
sudo pacman -S ufw
sudo ufw allow ssh
sudo ufw enable
sudo ufw status
```

## VPN (Mullvad)

```sh
sudo pacman -S mullvad-vpn-daemon mullvad-vpn-openrc
sudo rc-update add mullvad-daemon default
sudo rc-service mullvad-daemon start
mullvad status
mullvad account login <your_account_number>
mullvad relay list
mullvad relay set location se sto
mullvad connect
mullvad disconnect
```

## MacBook Air 2017 (`mac01`) Quirks

Use the [unencrypted Artix installation](artix-install.md#simple-unencrypted-installation-without-lvm-or-swap).

### Boot

Hold **Option** at startup and select the USB's **EFI Boot**

### Wi-Fi: Broadcom

`mac01` has a BCM4360. Check its PCI ID and driver in the live environment:
```sh
lspci -nnk | grep -A3 -i network
```

Install the proprietary `wl` driver  
`broadcom-wl-dkms` pulls in `dkms` as a dependency:
```sh
pacman -S --needed broadcom-wl-dkms
dkms status
ls /usr/lib/modules
```
Check that `dkms status` reports the module **installed**

After reboot, check `lspci -nnk | grep -A3 -i network` for `Kernel driver
in use: wl`, then follow the existing
[iwd setup and connection steps](artix-post-install.md#wireless-network-configuration).

### Apple keyboard

#### Default X layout

The `mac01` profile selects **Swedish (Macintosh)**, `se` variant `mac`, at
X startup and when toggling off the custom map


To keep the change, add
  `options hid_apple fnmode=2` to `/etc/modprobe.d/hid_apple.conf`; ensure
  `modconf` is in the mkinitcpio `HOOKS` and run `sudo mkinitcpio -P`


#### Option and Command

`hid_apple` is a Linux kernel driver for Apple keyboards. 
It handles Apple-specific keys and exposes the swap setting
in Linux, including outside X.

Test temporary swap:
```sh
echo 1 | sudo tee /sys/module/hid_apple/parameters/swap_opt_cmd
```
Physical **alt** now acts as Super and physical **cmd** acts as alt, 
matching their positions on the Lenovo. The swap also affects the right-side keys.


Preserve above by edit `/etc/modprobe.d/hid_apple.conf`:
```conf
options hid_apple swap_opt_cmd=1
```

Ensure `modconf` is in `/etc/mkinitcpio.conf`'s `HOOKS`, run

```bash
sudo mkinitcpio -P
```
then reboot and check that `cat /sys/module/hid_apple/parameters/swap_opt_cmd` prints `1`

#### Backlight and brightness

The mac01 xbindkeys configuration adds the confirmed keyboard-backlight keys using `brightnessctl`.  
The user must belong to `input` for brightnessctl's LED permissions.

References: [Apple keyboard](https://wiki.archlinux.org/title/Apple_Keyboard),
[Broadcom wireless](https://wiki.archlinux.org/title/Broadcom_wireless).

## VS Code binary install

The following is the original Linux binary install example; use the archive
name and extracted directory for the version being installed:

```sh
tar -xvzf code-stable-x64-1734606550.tar.gz
sudo mv Downloads/VSCode-linux-x64/ /opt/
sudo ln -s /opt/VSCode-linux-x64/bin/code /usr/local/bin/code
```

## Further references

- Source builds: [build overview](../install/build/README.md) and [build guide](build.md).
- Shell one-liners: [shell guide](shell.md).
- X11 session startup and debugging: [X11 guide](x11.md) and [XLibre](../install/build/xlibre/README.md).

## Lessons learned

### Keep `/bin/sh` pointing to a working shell

Removing `dash` left OpenRC unable to execute its scripts because `/bin/sh`
pointed to `dash`. When changing the `/bin/sh` link, make sure it still points
to a shell that is installed and working.

To recover, boot the Artix ISO and mount the installed root at `/mnt` using
the [LUKS + LVM recovery steps](artix-install.md#troubleshooting). Confirm
that Bash is installed in the mounted system, then restore the link before
rebooting:

```sh
test -x /mnt/bin/bash || exit 1
ln -sf bash /mnt/bin/sh
```
