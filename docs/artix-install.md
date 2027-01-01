# Artix installation guide

Artix Linux base installation with LVM on LUKS.

Printable step-by-step checklist: [Artix checklist](checklists/artix-checklist.md)

Alternative simple setup without LVM or swap,
[Unencrypted installation](#simple-unencrypted-installation-without-lvm-or-swap).

### Artix vs Arch tooling

- `basestrap` instead of `pacstrap`, `fstabgen` instead of `genfstab`,
  `artix-chroot` instead of `arch-chroot`.
- OpenRC replace systemd

## Pre-installation

Boot latest ISO (OpenRC variant)

### Keyboard layout
```
loadkeys sv-latin1
TERM=linux-m                                            # monochrome
setfont /usr/share/kbd/consolefonts/solar24x32.psfu.gz  # larger font
setfont -R                                              # reset
```

### Identify the target disk

```
fdisk -l
```
Look for your NVMe drive, typically `/dev/nvme0n1`  
Confirm size matches expectations before proceeding

### Erase disk

Run each pass separately. `dd` reports "No space left on device" at the end of
the disk. Before continuing, compare its byte count with the output of
`blockdev --getsize64 /dev/nvme0n1`
```bash
dd if=/dev/zero of=/dev/nvme0n1 bs=4096 iflag=fullblock oflag=direct status=progress
sync
```

```bash
dd if=/dev/urandom of=/dev/nvme0n1 bs=4096 iflag=fullblock oflag=direct status=progress
sync
```

## Installation

### Partition with fdisk

Target layout (UEFI, GPT):

| Partition | Mount | Size | Type |
|-----------|-------|------|------|
| nvme0n1p1 | /boot | 1G   | EFI System |
| nvme0n1p2 | LUKS container | rest | Linux filesystem |


```
fdisk /dev/nvme0n1
```
If warning about active swap partitions, do `swapoff -a`

Inside the interactive prompt, follow this sequence:
```
Command (m for help): g
Created a new GPT disklabel.

Command (m for help): n
Partition number (1-128, default 1): <Enter>
First sector: <Enter>
Last sector: +1G

Command (m for help): t
Partition type: <choose EFI System from the list; L shows available types>

Command (m for help): n
Partition number (2-128, default 2): <Enter>
First sector: <Enter>
Last sector: <Enter>    (uses all remaining space)

Command (m for help): p
(verify the table looks correct)

Command (m for help): w
```

Expected result:
```
/dev/nvme0n1p1   2048    2099199    1G      EFI System
/dev/nvme0n1p2   2099200 <end>      <rest>  Linux filesystem
```
**Note:** After writing, the kernel may not see both partitions immediately ("device busy"). Verify with `lsblk`

### Create the LUKS encrypted container

```bash
cryptsetup luksFormat /dev/nvme0n1p2
```

Open the container:
```bash
cryptsetup open /dev/nvme0n1p2 cryptroot
```
The decrypted container is now available at `/dev/mapper/cryptroot`

### Create LVM volumes inside LUKS (root + swap + home)

Install LVM tooling (`lvm2`) in the live ISO if needed

Create PV/VG/LVs:
```bash
pvcreate /dev/mapper/cryptroot
vgcreate vg0 /dev/mapper/cryptroot

# Adjust sizes as needed:
lvcreate -L 80G -n root vg0
lvcreate -L 16G -n swap vg0
lvcreate -l 100%FREE -n home vg0
```

Your logical volumes should now be located in `/dev/vg0/`. If you cannot find them,
use the next commands to bring up the module for creating device nodes and to make volume groups available:
```
# modprobe dm_mod
# vgscan
# vgchange -ay
```

### Format

```bash
mkfs.fat -F 32 /dev/nvme0n1p1
mkfs.ext4 /dev/vg0/root
mkfs.ext4 /dev/vg0/home
mkswap /dev/vg0/swap
```

### Mount

```bash
mount /dev/vg0/root /mnt
mkdir -p /mnt/home
mount /dev/vg0/home /mnt/home
mkdir -p /mnt/boot
mount /dev/nvme0n1p1 /mnt/boot
swapon /dev/vg0/swap
```

Verify:
```
$ lsblk
NAME           MAJ:MIN RM   SIZE RO TYPE  MOUNTPOINTS
nvme0n1        259:0    0 476.9G  0 disk
├─nvme0n1p1    259:1    0     1G  0 part  /boot
└─nvme0n1p2    259:2    0 475.9G  0 part
  └─cryptroot  254:0    0 475.9G  0 crypt
    ├─vg0-root 254:1    0    80G  0 lvm   /
    ├─vg0-swap 254:2    0    16G  0 lvm   [SWAP]
    └─vg0-home 254:3    0 379.9G  0 lvm   /home
```

### Network

Verify connectivity:
```
ping -c 3 artixlinux.org
```

### Update the system clock
Activate the NTP daemon to synchronize the computer's real-time clock:

```bash
rc-service chrony start

# Legacy pre spring 2026
# rc-service ntpd start
```

### Install base system

```
basestrap /mnt base base-devel openrc elogind-openrc lvm2
```
- `openrc` — init system
- `elogind-openrc` — session/seat management (replaces systemd-logind)
If you encounter errors, you can use the -i flag of basestrap ('interactive'). Example:
```bash
basestrap -i /mnt base
```

### Install a kernel

Install linux-firmware too  
```bash
basestrap /mnt linux-hardened linux-hardened-headers linux-firmware
#basestrap /mnt linux linux-firmware
```

and, nice to have during install
```bash
basestrap /mnt vim git openssh
```

### Generate fstab

> **Note:** `basestrap` must have run first — it creates `/mnt/etc/`. If you get "no such file or directory", run `mkdir -p /mnt/etc` and retry.

```
fstabgen -U /mnt >> /mnt/etc/fstab
```
Inspect the result and make sure all are listed (`/`, `/home`, `/boot`, and swap):

---
### Chroot into the new system

```bash
artix-chroot /mnt bash
```

Set up a root password
```bash
passwd
```

Initializing the keyring:
```bash
pacman -Sy
pacman-key --init
pacman-key --populate artix
```

### Network

Replace `myhost` consistently with the chosen hostname:
```sh
echo 'myhost' > /etc/hostname
echo 'hostname="myhost"' > /etc/conf.d/hostname
```

Configure `/etc/hosts`:
```
127.0.0.1   localhost
::1 localhost
127.0.1.1   myhost.localdomain myhost
```

```
pacman -S dhcpcd dhcpcd-openrc
rc-update add dhcpcd default
```
`dhcpcd` handles wired ethernet

### Configure the system clock
Set the time zone:
```bash
ln -sf /usr/share/zoneinfo/Europe/Stockholm /etc/localtime
```
Run hwclock to generate /etc/adjtime:
```bash
hwclock --systohc
```

### Locale

Edit `/etc/locale.gen` and uncomment `en_US.UTF-8 UTF-8`, then:
```bash
locale-gen
echo "LANG=en_US.UTF-8" > /etc/locale.conf
```
```
echo 'keymap="sv-latin1"' > /etc/conf.d/keymaps
```

### mkinitcpio.conf

```bash
vim /etc/mkinitcpio.conf
```
Add `encrypt` and `lvm2` to HOOKS:
```bash
HOOKS=(base udev autodetect microcode modconf kms keyboard keymap consolefont encrypt lvm2 block filesystems fsck)
```
**Note:** `keyboard keymap consolefont` must come *before* `encrypt` so the keyboard is active when the LUKS passphrase prompt appears at boot

```bash
pacman -S cryptsetup cryptsetup-openrc glibc mkinitcpio
###
mkinitcpio -p linux-hardened
```

### Bootloader (GRUB)

```bash
pacman -S grub efibootmgr
````

```bash
grub-install --target=x86_64-efi --efi-directory=/boot --bootloader-id=grub
```

Append UUID to `/etc/default/grub`
```bash
blkid -s UUID -o value /dev/nvme0n1p2 >> /etc/default/grub
```
or `:r!blkid` somewhere inside `/etc/default/grub`

then replace `<uuid>` like so:
```sh
GRUB_CMDLINE_LINUX_DEFAULT="loglevel=3 quiet cryptdevice=UUID=<uuid>:cryptroot root=/dev/vg0/root [amdgpu.dcdebugmask=0x610]"
```
amdgpu quirk, see: [docs/hardware.md](hardware.md)
```bash
grub-mkconfig -o /boot/grub/grub.cfg
```

### Exit chroot and reboot

```
exit
umount -R /mnt
reboot
```

Remove the ISO/USB when the machine powers off.

---

## Troubleshooting

### Recover the LUKS + LVM root

Boot from the Artix ISO and identify the encrypted partition with `lsblk -f`  
Unlock it and activate the LVM volume group:
```bash
cryptsetup open /dev/nvme0n1p2 cryptroot
vgscan
vgchange -ay
```

After activating the volume group, mount its root logical volume:
```sh
mount /dev/vg0/root /mnt
mkdir -p /mnt/home /mnt/boot
mount /dev/vg0/home /mnt/home
mount /dev/nvme0n1p1 /mnt/boot
artix-chroot /mnt /bin/bash
```

If your setup uses different device, volume-group, or logical-volume names,
substitute those shown by `lsblk -f`, `pvs`, `vgs`, and `lvs`.

## References

- Artix: Installation With Full Disk Encryption
<https://wiki.artixlinux.org/Main/InstallationWithFullDiskEncryption>

- Arch: LVM on LUKS
<https://wiki.archlinux.org/title/Dm-crypt/Encrypting_an_entire_system#LVM_on_LUKS>

- Arch: Install Arch Linux on LVM
<https://wiki.archlinux.org/title/Install_Arch_Linux_on_LVM>

- The Rad Lectures: Step-by-Step Artix Linux Install
<https://www.radleylewis.com/lab/guides/artix-openrc-install-guide/>

## Further notes

### Simple unencrypted installation without LVM or swap

After [Partition with fdisk](#partition-with-fdisk) above, instead do

#### Format and mount

```sh
mkfs.fat -F 32 /dev/nvme0n1p1
mkfs.ext4 /dev/nvme0n1p2
mount /dev/nvme0n1p2 /mnt
mkdir -p /mnt/boot
mount /dev/nvme0n1p1 /mnt/boot
```

#### Install the base system

Synchronize the live system clock before installing:
```sh
rc-service chrony start
```

Install the base system, kernel, firmware, bootloader tools, and networking
packages. This uses the standard Linux kernel:

```sh
basestrap /mnt base base-devel openrc elogind-openrc linux \
  linux-headers linux-firmware grub efibootmgr \
  sudo vim git openssh
```

Generate and inspect the filesystem table:

```sh
fstabgen -U /mnt >> /mnt/etc/fstab
cat /mnt/etc/fstab
```

Check that it lists the root filesystem and `/boot`.  
Then enter the installed system:
```sh
artix-chroot /mnt bash
```

#### Configure the installed system

The following commands run **inside the chroot**, as root.

Set the root password and initialize the package keyring:
```sh
passwd
pacman-key --init
pacman-key --populate artix
```

##### Network

Replace `myhost` consistently with the chosen hostname:
```sh
echo 'myhost' > /etc/hostname
echo 'hostname="myhost"' > /etc/conf.d/hostname
```

Configure `/etc/hosts`:
```
127.0.0.1   localhost
::1 localhost
127.0.1.1   myhost.localdomain myhost
```

```
pacman -S dhcpcd dhcpcd-openrc
rc-update add dhcpcd default
```
`dhcpcd` handles wired ethernet

##### Configure the system clock
```sh
ln -sf /usr/share/zoneinfo/Europe/Stockholm /etc/localtime
hwclock --systohc
```

##### Locale

Edit `/etc/locale.gen` with `vi`, uncomment `en_US.UTF-8 UTF-8`, then run:

```sh
locale-gen
echo 'LANG=en_US.UTF-8' > /etc/locale.conf
```

For a Swedish console keyboard, also set:
```sh
echo 'keymap="sv-latin1"' > /etc/conf.d/keymaps
```

##### Install the bootloader

Install GRUB to the mounted EFI
partition and generate its configuration:

```sh
grub-install --target=x86_64-efi --efi-directory=/boot --bootloader-id=grub
grub-mkconfig -o /boot/grub/grub.cfg
```

If `grub-install` reports that EFI variables are unavailable, check that the
ISO was booted in UEFI mode. Do not reboot until the bootloader command
succeeds.

#### Reboot and continue

Exit the chroot, unmount the target filesystems, and reboot:

```sh
exit
umount -R /mnt
reboot
```
