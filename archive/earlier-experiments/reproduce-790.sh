#!/bin/sh
# Author: Carter Schonwald
# Adapted workload from fstests generic/790; additional inode/type assertions.
# Runs only in the disposable RAM-root Alpine guest. Preserves the image.
set -eu
fstype=${1:?Specify btrfs, ext4, or xfs}
case "$fstype" in btrfs|ext4|xfs) ;; *) exit 2 ;; esac
test "$(uname -s)" = Linux
test -d /.modloop
image="/root/fs790-${fstype}.img"
mnt="/mnt/fs790-${fstype}"
map="fs790-${fstype}"
mapped="/dev/mapper/$map"
test ! -e "$image"
test ! -e "$mapped"
modprobe dm-flakey
truncate -s 536870912 "$image"
loop=$(losetup -f)
losetup "$loop" "$image"
echo "EXPERIMENT filesystem=$fstype kernel=$(uname -r)"
losetup "$loop"
# Ensure the formatter target is exactly our newly attached guest loop device.
test "$(cat /sys/block/${loop##*/}/loop/backing_file)" = "$image"
case "$fstype" in
  btrfs) mkfs.btrfs -f "$loop" ;;
  ext4) mkfs.ext4 -F "$loop" ;;
  xfs) mkfs.xfs -f "$loop" ;;
esac
dmsetup create "$map" --table "0 1048576 flakey $loop 0 180 0"
mkdir "$mnt"
mount "$mapped" "$mnt"
mkdir "$mnt/foo"
xfs_io -c syncfs "$mnt"
rmdir "$mnt/foo"
mkdir "$mnt/dir1" "$mnt/dir2"
touch "$mnt/foo"
ln "$mnt/foo" "$mnt/dir2/link"
xfs_io -c fsync "$mnt/dir2"
xfs_io -c fsync "$mnt"
# Match fstests' no-freeze write-drop transition and remount recovery.
dmsetup suspend --nolockfs "$map"
dmsetup load "$map" --table "0 1048576 flakey $loop 0 0 180 1 drop_writes"
dmsetup resume "$map"
umount "$mnt"
dmsetup suspend --nolockfs "$map"
dmsetup load "$map" --table "0 1048576 flakey $loop 0 180 0"
dmsetup resume "$map"
mount "$mapped" "$mnt"
ls -lniR "$mnt"
test -d "$mnt/dir1"
test -d "$mnt/dir2"
test -f "$mnt/foo"
test -f "$mnt/dir2/link"
test "$(stat -c '%d:%i' "$mnt/foo")" = "$(stat -c '%d:%i' "$mnt/dir2/link")"
test "$(stat -c '%h' "$mnt/foo")" -eq 2
stat -c 'RECOVERED device=%d inode=%i nlink=%h type=%F path=%n' \
  "$mnt/foo" "$mnt/dir2/link"
echo "PASS: $fstype recovered both directories and both names of the same inode"
umount "$mnt"
dmsetup remove "$map"
losetup -d "$loop"
echo "PRESERVED: $image"
