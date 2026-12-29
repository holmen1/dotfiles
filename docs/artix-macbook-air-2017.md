# MacBook Air 2017 (`mac01`): Artix notes

Use the [unencrypted Artix installation](artix-install.md#simple-unencrypted-installation-without-lvm-or-swap).
These are the Mac-specific additions. Wi-Fi has been reported working on
`mac01`; the remaining notes have not been verified there.

## Boot

Hold **Option** at startup and select the USB's **EFI Boot**. When installing
GRUB to the new, dedicated EFI partition, use the Mac's fallback boot path
instead of the guide's `grub-install` command:

```sh
grub-install --target=x86_64-efi --efi-directory=/boot --removable
```

Then generate `grub.cfg` as in the main guide. `--removable` overwrites the
EFI fallback bootloader: do not use it blindly on a shared EFI partition.
After installation, hold Option and select the internal **EFI Boot**.

## Wi-Fi: Broadcom

Have USB Ethernet or tethering available during installation and until Wi-Fi
works after reboot. `mac01` has a BCM4360. Check its PCI ID and driver in the
live environment:

```sh
lspci -nnk | grep -A3 -i network
```

Install the proprietary `wl` driver **inside the installed system's
chroot**, before the first reboot. The base guide installs `linux-headers`;
`broadcom-wl-dkms` pulls in `dkms` as a dependency:

```sh
pacman -S --needed broadcom-wl-dkms
dkms status
ls /usr/lib/modules
```

`broadcom-wl-dkms` is in Artix's
[world repository](https://packages.artixlinux.org/packages/world/x86_64/broadcom-wl-dkms/).
Check that `dkms status` reports the module **installed** for the target
kernel version listed under `/usr/lib/modules`. `uname -r` inside a chroot
reports the live USB's kernel, not necessarily the installed one. If the
build fails, resolve the reported error before rebooting.

After reboot, check `lspci -nnk | grep -A3 -i network` for `Kernel driver
in use: wl`, then follow the existing
[iwd setup and connection steps](artix-post-install.md#wireless-network-configuration).
Test both IP and DNS before disconnecting Ethernet. Keep matching kernel
headers installed for future kernel updates. The driver is also in
[mac01-pre.list](../install/hosts/Linux/packages/mac01-pre.list). When
following the base guide, that list needs neither a separate `dkms` entry
nor another `linux-headers` entry.

## Apple keyboard

- The top row normally sends media keys; hold **Fn** for F1–F12. To reverse
  that behaviour temporarily, on the running system:

  ```sh
  cat /sys/module/hid_apple/parameters/fnmode
  echo 2 | sudo tee /sys/module/hid_apple/parameters/fnmode
  ```

  If the parameter does not exist, inspect the loaded keyboard driver rather
  than assuming `hid_apple`. To keep the change, add
  `options hid_apple fnmode=2` to `/etc/modprobe.d/hid_apple.conf`; ensure
  `modconf` is in the mkinitcpio `HOOKS` and run `sudo mkinitcpio -P`.
  Reboot and test. Use `1` for media keys by default.

### Default X layout

The `mac01` profile selects **Swedish (Macintosh)**, `se` variant `mac`, at
X startup and when toggling off the custom map. This does not change the
console keymap or the custom map. After updating the repository and restarting
X, verify the default layout on `mac01`.

### Option and Command

`hid_apple` is a Linux kernel driver for Apple keyboards, not software left
over from macOS. It handles Apple-specific keys and exposes the swap setting
in Linux, including outside X.

The temporary swap was tested successfully on `mac01`:

```sh
echo 1 | sudo tee /sys/module/hid_apple/parameters/swap_opt_cmd
```

Left of the space bar, physical **Option** now acts as Super and physical
**Command** acts as Alt, matching their positions on the Lenovo. With the
custom XKB map active, Option operates the Super layer; dwm's Alt-based
`M-Enter` uses Command. The swap also affects the right-side keys.

**Not yet persistent:** creating the configuration failed; the error has
not been identified. Once resolved, put the following in
`/etc/modprobe.d/hid_apple.conf`, preserving any existing options:

```conf
options hid_apple swap_opt_cmd=1
```

If also setting `fnmode`, put both options on the same line. Ensure `modconf`
is in `/etc/mkinitcpio.conf`'s `HOOKS`, run `sudo mkinitcpio -P`, then reboot
and check that `cat /sys/module/hid_apple/parameters/swap_opt_cmd` prints `1`.
Until then, reapply the temporary command after reboot.

The [mac01 xbindkeys configuration](../config/articmacinstall/.xbindkeysrc)
adds the confirmed keyboard-backlight keys using `brightnessctl`. The user
must belong to `input` for brightnessctl's LED permissions; log out and back
in after changing groups. The group also permits reading input events.

The mac01 profile selects `articmacinstall` instead of `artixinstall`. If the
old package is already stowed, unstow it before linking the new one:

```sh
stow -d ~/repos/dotfiles/config -t ~ -D artixinstall
stow -d ~/repos/dotfiles/config -t ~ articmacinstall
```

Restart X to load the new bindings. The screen-brightness and audio bindings
still use `xbacklight` and `amixer`.

For the repository's custom CapsLock and Super layer, see
[XKB configuration](../config/xkb/README.md). It is separate from the
console keymap and is enabled through `xkb-toggle` in X.

References: [Apple keyboard](https://wiki.archlinux.org/title/Apple_Keyboard),
[Broadcom wireless](https://wiki.archlinux.org/title/Broadcom_wireless).
