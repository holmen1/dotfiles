#!/bin/sh
# Artix Linux

set -e

SERVICE=$1
sudo sysrc "${SERVICE}_enable=YES"

