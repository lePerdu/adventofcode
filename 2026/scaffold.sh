#!/bin/sh

if [ $# -ne 1 ]; then
    echo "usage: $0 DAY_NUMBER" >&2
    exit 1
fi

project_root="$(dirname "$0")"

day="$1"
base_name="day${day}"
file_name="${base_name}.adb"

sed -i 's/\(\s*\)##DAYN##/\1"'"${base_name}"'",\n\0/' \
    "$project_root/alire.toml"
sed -i 's/\(\s*\)--DAYN--/\1"'"${file_name}"'",\n\0/' \
    "$project_root/adventofcode2026.gpr"
sed -e "s/Day_Template/Day${day}/" -e "s/dayTemplate/day${day}/" \
    "$project_root/src/day_template.adb" >"$project_root/src/${file_name}"
touch "$project_root/input/day$day.txt" \
    "$project_root/input/day$day-example.txt"
