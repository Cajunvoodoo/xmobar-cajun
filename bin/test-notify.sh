#!/usr/bin/env bash

notify-send -a firefox "Download finished" "file.zip"
sleep 1
notify-send -a Slack -t 3000 "New message" "expires after 3s"
sleep 1
notify-send -a notify-send -u critical "Critical" "stays until clicked"
