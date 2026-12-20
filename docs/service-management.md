# Service management

Artix, FreeBSD, and OpenBSD use different rc-style service management systems

## Commands

| Action | Artix (OpenRC) | FreeBSD (rc) | OpenBSD (rc.d/rcctl) |
| --- | --- | --- | --- |
| Status | `sudo rc-service <service> status` | `sudo service <service> status` | `doas rcctl check <service>` |
| Start now | `sudo rc-service <service> start` | `sudo service <service> start` | `doas rcctl start <service>` |
| Stop now | `sudo rc-service <service> stop` | `sudo service <service> stop` | `doas rcctl stop <service>` |
| Restart now | `sudo rc-service <service> restart` | `sudo service <service> restart` | `doas rcctl restart <service>` |
| Enable at boot | `sudo rc-update add <service> default` | `sudo sysrc <service>_enable=YES` | `doas rcctl enable <service>` |
| Disable at boot | `sudo rc-update del <service> default` | `sudo sysrc <service>_enable=NO` | `doas rcctl disable <service>` |
| Inspect | `rc-update show` | `service -e` | `rcctl ls on` |

Starting, stopping, and restarting change the running state, not whether a
service starts at boot. `rc-update show` displays runlevel assignments;
`service -e` lists enabled FreeBSD service scripts; `rcctl ls on` lists enabled
OpenBSD services.

## Artix: OpenRC

OpenRC manages which runlevels start services. Installing a service does not
necessarily start it or enable it at boot. Artix packages often provide an
`-openrc` variant with the OpenRC service scripts.

Use the service's name, which may differ from its package name. Service
scripts are in `/etc/init.d/`; service-specific settings commonly live in
`/etc/conf.d/<service>`.

For example, start D-Bus now with `sudo rc-service dbus start`, and enable it
for future boots with `sudo rc-update add dbus default`.

## FreeBSD: rc

FreeBSD uses its own rc system, not OpenRC. Base service scripts are in
`/etc/rc.d/`, and installed packages commonly put theirs in
`/usr/local/etc/rc.d/`. Persistent service settings are in `/etc/rc.conf`;
use `sysrc` to change them.

`service` operates on the running system; `sysrc` changes whether a service
starts at boot. For example, `sudo sysrc sshd_enable=YES` enables SSH at boot,
and `sudo service sshd start` starts it now.

## OpenBSD: rc.d and rcctl

OpenBSD uses base service scripts in `/etc/rc.d/` and package service scripts
that are also commonly placed there. Persistent service settings are stored in
`/etc/rc.conf.local`; use `rcctl` to enable and configure them.

`rcctl` separates the running state from the boot configuration. For example,
`doas rcctl enable sshd` enables SSH at boot, while `doas rcctl start sshd`
starts it now. `doas rcctl check sshd` reports whether the service is running.
Use `rcctl ls on` to list services enabled at boot and `rcctl ls started` to
list running services.

Some tasks use a different service and configuration on each OS. For wired
DHCP, Artix commonly runs `dhcpcd`; FreeBSD configures the interface in
`/etc/rc.conf` (for example with `sysrc ifconfig_re0="DHCP"`) and applies it
with `service netif restart`. OpenBSD uses `/etc/hostname.<interface>` for
network configuration and applies changes with `doas sh /etc/netstart
<interface>`; it uses DHCP with `inet autoconf`.
