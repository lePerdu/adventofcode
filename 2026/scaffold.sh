#!/bin/sh

day="$1"
base_name="day${day}"
file_name="${base_name}.adb"

sed -i 's/\(\s*\)##DAYN##/\1"'"${base_name}"'",\n\0/' alire.toml
sed -i 's/\(\s*\)--DAYN--/\1"'"${file_name}"'",\n\0/' adventofcode2026.gpr
sed -e s/Day_Template/Day${day}/ -e s/dayTemplate/day${day}/ src/day_template.adb >"src/${file_name}"
