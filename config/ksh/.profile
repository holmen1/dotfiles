# Minimal ksh login profile for root.
# Not stowed. Copy this file to ~root/.profile and .kshrc to ~root/.kshrc.
export PATH=/usr/sbin:/usr/bin:/sbin:/bin
umask 077
ENV="$HOME/.kshrc"
export ENV
