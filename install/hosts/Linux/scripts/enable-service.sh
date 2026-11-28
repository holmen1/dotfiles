#!/bin/sh
# Artix Linux

set -e

SERVICE=$1
sudo rc-update add "$SERVICE" default

