# shellcheck shell=sh
# Shared countdown before starting X; each login profile decides when to run it.
clear
echo ""
fastfetch --logo "none"
echo ""

for i in 6 5 4 3 2 1; do
    # Force output flush and overwrite the same line
    printf '\rStarting X in %s... Press Ctrl+C to abort' "$i"
    sleep 1
done

# Clear the countdown line and show final message
printf '\rStarting X now...                          \n'
sleep 0.5

# Clear terminal completely before starting X to prevent artifacts
clear
# XLibre on FreeBSD needs a kept tty so libseat stays active on first start.
exec startx -- -keeptty
