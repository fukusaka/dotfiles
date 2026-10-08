#!/bin/bash

PID_FILE="/tmp/caffeinate.pid"

if [ -f "$PID_FILE" ] && ps -p "$(cat $PID_FILE)" >/dev/null 2>&1; then
  # 停止
  kill "$(cat $PID_FILE)"
  rm -f "$PID_FILE"
  echo "caffeinate stopped"
else
  # 起動
  nohup caffeinate -di >/dev/null 2>&1 &
  echo $! > "$PID_FILE"
  echo "caffeinate started"
fi

