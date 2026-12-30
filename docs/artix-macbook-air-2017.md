# MacBook Air 2017 (`mac01`): Artix notes

Use the [unencrypted Artix installation](artix-install.md#simple-unencrypted-installation-without-lvm-or-swap).

## Boot

TODO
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

## Apple keyboard

### Default X layout

The `mac01` profile selects **Swedish (Macintosh)**, `se` variant `mac`, at
X startup and when toggling off the custom map


To keep the change, add
  `options hid_apple fnmode=2` to `/etc/modprobe.d/hid_apple.conf`; ensure
  `modconf` is in the mkinitcpio `HOOKS` and run `sudo mkinitcpio -P`


### Option and Command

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


### Backlight and brightness

The mac01 xbindkeys configuration adds the confirmed keyboard-backlight keys using `brightnessctl`.  
The user must belong to `input` for brightnessctl's LED permissions.



References: [Apple keyboard](https://wiki.archlinux.org/title/Apple_Keyboard),
[Broadcom wireless](https://wiki.archlinux.org/title/Broadcom_wireless).
