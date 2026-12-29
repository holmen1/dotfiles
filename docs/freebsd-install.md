# FreeBSD installation guide

***Differences*** from Arch/Artix
- `bash` located in /usr/local/bin. So #!/bin/bash won't work.
- mount -t msdosfs
- GNU make vs BSD make — Use `gmake` for GNU Makefiles; FreeBSD's default `make` is BSD make with different syntax
- Header ordering in C network programming — On FreeBSD, include `<sys/types.h>` before `<sys/socket.h>` and other network headers to avoid compilation errors

## Pre-installation

FreeBSD installation files are available at the [FreeBSD](https://www.freebsd.org/where/)
download page


```bash
dd if=FreeBSD-{rel-latest}-RELEASE-amd64-memstick.img of=/dev/da0 bs=1M conv=sync
```
`-memstick.img` contains source and ports

## Guided installation

Once the system boots from the installation media, 
a text-based installation program named `bsdinstall` starts, chose defaults, use ethernet

otherwise my choice, see the [archived bsdinstall log](archive/bsdinstall_log.txt).

## Disaster recovery

1. **Reboot and enter single-user mode** from the boot menu.
2. At the prompt, remount filesystems:
	```
	mount -u /
	mount -a
	```
3. Check `/etc/rc.conf`
4. Check for recent changes to `/etc/sysctl.conf` or `/etc/ttys`
5. If you enabled xxx at the system level, disable it:
	```
	service xxx stop
	sysrc xxx_enable=NO
	```

## Post install

### Network

Verify that networking works before installing packages or cloning the
repository

```sh
ifconfig -a
cat /etc/rc.conf
netstat -rn
cat /etc/resolv.conf
```

Add one `network` block per Wi-Fi network to `/etc/wpa_supplicant.conf`:
```conf
ctrl_interface=/var/run/wpa_supplicant
eapol_version=1
ap_scan=1
fast_reauth=1

network={
    ssid="first-network-name"
    psk="first-network-password"
    priority=20
}

network={
    ssid="second-network-name"
    psk="second-network-password"
    priority=10
}
```
wpa_supplicant prefers the one with the higher `priority` value

Find the wireless device interface. The commands below use `iwm0` as an
example; substitute your device name:
```bash
sysctl net.wlan.devices
```
```bash
sysrc wlans_iwm0="wlan0"
sysrc ifconfig_wlan0="WPA DHCP"
```

```bash
sysrc create_args_wlan0="country SE regdomain etsi2"
```
```bash
service netif restart
```

Check connectivity with `ping -c 3 1.1.1.1` and `ping -c 3 freebsd.org`


### Prepare the account

Ensure groups: wheel video
```sh
sudo pw groupmod video -m username
```

Install small set of useful tools:
```sh
pkg install git bash sudo lsblk
```

Set Bash as your login shell:
```sh
chsh -s /usr/local/bin/bash
```

### Sudo without password

Edit sudoers using `EDITOR=vim visudo` and enable:
```conf
%wheel ALL=(ALL:ALL) NOPASSWD: ALL
```
If `/usr/local/etc/sudoers.d/00_user` contains a user-specific rule, check
whether it overrides the wheel policy. Verify group membership with `groups`.

### Hostname

Set your chosen hostname; it must match a profile in `install/hosts/FreeBSD/`.
```sh
sudo sysrc hostname="your-hostname"
sudo service hostname restart
hostname -s
```

### Configure git

```sh
git config --global user.name $USER
git config --global user.email $USER@gmail.com
```

### SSH

```sh
chmod 700 .ssh
doas mount -t msdosfs /dev/sd<xy> /mnt/usb
cp /mnt/usb/id_ed25519* ~/.ssh/
chmod 600 ~/.ssh/id_ed25519
ssh -T git@github.com
```

### Run the BSD setup

Clone the repository over HTTPS so the clone itself does not require an SSH
key:

```sh
mkdir -p ~/repos
cd ~/repos
git clone https://github.com/holmen1/dotfiles.git
cd ~/repos/dotfiles
```

Include the selected X server, graphics driver, `x11/xinit`, `x11/xterm`, and
the `st` build dependencies (`devel/pkgconf`, `print/freetype2`, `x11/libX11`,
`x11-fonts/libXft`, and `x11-fonts/fontconfig`) if they are not already installed

```sh
./install/hosts/FreeBSD/scripts/install-packages.sh <hostname-post.list
```

### Terminal
Build and install `st`:
```sh
./install/build/st/build-st.sh
./install/build/st/install-st.sh
```

### Prepare graphics

Configure the graphics driver for the machine. For Intel graphics using
`i915kms`, ensure `graphics/drm-kmod` installed
```sh
sudo sysrc kld_list+=i915kms
sudo kldload i915kms
```

### Early X test

From the TTY, test X with a temporary `~/.xinitrc`
```sh
echo 'exec xterm' > ~/.xinitrc
startx -- -keeptty
```
From `xterm`, start a larger `st` for the rest of the setup:
```sh
st -g 160x45+0+0 &
```
Adjust the columns and rows to fit the screen

### Link and build the desktop

Link dotfiles, build and install dwm, and link `dmenu-menu` and `xkb-toggle`:
```sh
./install/hosts/scripts/configure-build-install-link.sh
```

For troubleshooting, see the [X11 guide](x11.md).


### Autologin

Edit
`/etc/gettytab`
```bash
# Autologin - automatically log in as username
#

Al|Autologin:\
	:ht:np:sp#115200:al=username:
```
and
`/etc/ttys`
```bash
`---`ttyv0	"/usr/libexec/getty Pc"		xterm	onifexists secure
`+++`ttyv0	"/usr/libexec/getty Al"		xterm	onifexists secure
```

### Setting Brightness and Volume Keybindings with xbindkeys

Enable ACPI in
`/boot/loader.conf`
```bash
[...]
acpi_video_load="YES"
```

## Package management

### Usage
```bash
# Update all packages
sudo pkg upgrade

# Install a new package
sudo pkg install <package-name>

# Search for packages
pkg search <keyword>

# Remove a package
sudo pkg delete <package-name>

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

### Building from Ports (For Custom/Latest Builds)

#### Setting Up the Ports Tree
```bash
# Initial clone (if /usr/ports doesn't exist)
sudo git clone --depth 1 https://git.freebsd.org/ports.git /usr/ports

# Update existing ports tree
sudo git -C /usr/ports pull
```

#### Resolving Package Conflicts
If you encounter registration conflicts during installation:
```bash
# Force package registration (use cautiously)
sudo make install clean FORCE_PKG_REGISTER=YES
```

**Warning:** Only use `FORCE_PKG_REGISTER` when you're certain the conflicting package has been properly removed and the conflict is a registration artifact.

#### Port Build Options
During port builds, you'll see configuration dialogs with checkboxes for features. Understanding these helps avoid build issues and unnecessary bloat.

**Common options and recommendations:**

| Option | Description | Recommendation |
|--------|-------------|----------------|
| `DOCS` | Install documentation | Disable to save space (~5-50MB per port) |
| `EXAMPLES` | Install example files | Disable unless learning the software |
| `NLS` | Native Language Support (translations) | Disable if you only use English (saves 10-50MB) |
| `X11` | X Window System support | Keep enabled if using a GUI |
| `WAYLAND` | Wayland support | Disable if using X11 only |
| `DEBUG` | Debug symbols | Disable unless developing (adds significant size) |
| `IPV6` | IPv6 protocol support | Keep enabled (modern standard) |
| `TEST` | Build and run tests | Disable (only for development) |

**Best practices for beginners:**
1. **First build:** Accept all defaults - they're tested and safe
2. **Rebuilding for optimization:** Disable `DOCS`, `EXAMPLES`, `NLS`, `DEBUG` to save ~20-30% space
3. **Critical ports (gcc, llvm):** Use defaults - wrong options can break your system
4. **Desktop applications:** Verify `X11` is enabled

**Configuration commands:**
```bash
# Configure build options interactively
cd /usr/ports/category/portname
sudo make config

# Configure port and all its dependencies (careful - many dialogs)
sudo make config-recursive

# Reset to defaults if you made mistakes
sudo make rmconfig

# Show current configuration without dialog
make showconfig
```

**Time/space tradeoffs:**
- Disabling `DOCS`, `NLS`, `EXAMPLES`: Saves disk space, minimal impact on build time
- Disabling optional features (e.g., `WAYLAND` when using X11): Reduces dependencies, faster builds
- Enabling `DEBUG`: Significantly increases binary size (+50-200%) and build time (+10-30%)



### Export installed packages
Keeping a list of all explicitly installed packages can be useful to backup a system or quicken the installation of a new one.

**Export manually installed packages:**
```bash
pkg query -e '%a = 0' %o > pkglist.txt
```

**Inspect repository metadata for manually installed packages:**

Repository names vary by configuration, and local or missing repository
metadata does not reliably prove that a package was built from ports. Check
the results before using them to decide what to rebuild.

```bash
# Example: packages recorded as coming from FreeBSD-ports
pkg query -e '%a = 0' '%R %o' | awk '$1 == "FreeBSD-ports" {print $2}' > pkg-installed.txt

# Example: packages recorded with another or empty repository name
pkg query -e '%a = 0' '%R %o' | awk '$1 != "FreeBSD-ports" && $1 != "FreeBSD-base"  {print $2}' > port-built.txt
```

**Query field meanings:**
- `%a` - Automatic flag (0 = manually installed, 1 = dependency)
- `%o` - Origin (e.g., `x11/xorg`)
- `%R` - Repository name (e.g., `FreeBSD`, empty for local builds)
- `%n` - Package name only


---

### Migrating a Port to a Binary Package
When a previously ports-only package becomes available via `pkg`:

1. **Verify it's available:**
   ```bash
   pkg search <name>
   ```
2. **Deinstall the port-built version:**
   ```bash
   sudo pkg delete -f <portname>
   sudo pkg autoremove
   ```
3. **Install the binary package:**
   ```bash
   sudo pkg install <name>
   ```
4. **Update tracking files:** Move the entry from `<hostname>-foreign.list` to
   `<hostname>-post.list` under `install/hosts/FreeBSD/packages/`.

## SSH server (remote login)

```sh
sudo sysrc sshd_enable=YES
sudo service sshd start
sudo service sshd status
```

## Further references

- Source builds: [build overview](../install/build/README.md) and [build guide](build.md).
- Shell one-liners: [shell guide](shell.md).
- X11 session startup and debugging: [X11 guide](x11.md).
