#!/bin/bash

# Wi-Fi (matches .i3status.conf: "W: %essid" / "W: down")
wifi_summary="$(/usr/sbin/ipconfig getsummary en0 2>/dev/null)"
if echo "$wifi_summary" | grep -q "LinkStatusActive : TRUE"; then
  ssid="$(echo "$wifi_summary" | awk -F' : ' '/^[[:space:]]*SSID[[:space:]]*:/ {print $2; exit}')"
  if [ -n "$ssid" ] && [ "$ssid" != "<redacted>" ]; then
    wifi="W: $ssid"
  else
    wifi="W: up"
  fi
else
  wifi="W: down"
fi

# Battery (matches .i3status.conf: "%status %percentage %remaining")
batt_line="$(/usr/bin/pmset -g batt | awk 'NR==2')"
pct="$(echo "$batt_line" | grep -oE '[0-9]+%' | head -n1)"
rem="$(echo "$batt_line" | grep -oE '[0-9]+:[0-9]+ remaining' | awk '{print $1}')"
if echo "$batt_line" | grep -q "discharging"; then
  bstat="BAT"
elif echo "$batt_line" | grep -q "charging"; then
  bstat="CHR"
else
  bstat="FULL"
fi
if [ -n "$rem" ]; then
  batt="$bstat $pct $rem"
else
  batt="$bstat $pct"
fi

# Timestamp (matches .i3status.conf: "%Y-%m-%d %H:%M:%S")
now="$(date '+%Y-%m-%d %H:%M:%S')"

sketchybar --set "$NAME" label="$wifi | $batt | $now"
