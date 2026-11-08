"""Author: Carter Schonwald. Run only inside the disposable Linux guest.

Creates a fresh image; injects write errors via its dedicated dm-flakey map.
Records syscall outcomes and payload observations, including failed cleanup.
"""

import argparse
import json
import os
import platform
import subprocess
import time
from pathlib import Path


def report(event: str, **fields: object) -> None:
    print(json.dumps({"event": event, **fields}), flush=True)


def command(*args: str) -> str:
    result = subprocess.run(args, capture_output=True, text=True, check=False)
    report("command", argv=args, code=result.returncode,
           stdout=result.stdout, stderr=result.stderr)
    result.check_returncode()
    return result.stdout.strip()


def sync(fd: int, label: str) -> None:
    try:
        os.fsync(fd)
        report(label, result=0)
    except OSError as error:
        report(label, errno=error.errno, message=str(error))


def read(fd: int, label: str, offset: int = 0) -> None:
    try:
        data = os.pread(fd, 4096, offset)
        report(label, offset=offset, size=os.fstat(fd).st_size,
               length=len(data), old=data == b"A" * 4096,
               new=data == b"B" * 4096, zero=data == bytes(4096),
               byte_values=sorted(set(data)))
    except OSError as error:
        report(label, errno=error.errno, message=str(error))


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("filesystem", choices=["ext4", "xfs", "btrfs"])
    parser.add_argument("--operation", choices=["overwrite", "append"], default="overwrite")
    parser.add_argument("--rewrite", action="store_true")
    parser.add_argument("--remount", action="store_true")
    parser.add_argument("--observers", action="store_true")
    parser.add_argument("--snapshot", action="store_true")
    parser.add_argument("--no-fault", action="store_true")
    parser.add_argument("--keep-image", action="store_true")
    args = parser.parse_args()
    if args.snapshot and args.filesystem != "btrfs":
        parser.error("--snapshot requires btrfs")
    offset = 4096 if args.operation == "append" else 0
    if platform.system() != "Linux" or Path("/proc/sys/kernel/hostname").read_text().strip() != "localhost":
        raise RuntimeError("Expected the disposable Linux guest named localhost")
    name = "fsretry-" + args.filesystem + "-" + str(time.time_ns())
    directory = Path("/root") / name
    directory.mkdir()
    image = directory / "disk.img"
    with image.open("xb") as stream:
        stream.truncate(512 * 1024 * 1024)
    mount = directory / "mount"
    mount.mkdir()
    source_directory = mount / "source" if args.snapshot else mount
    payload = source_directory / "payload"
    report("environment", kernel=platform.release(), filesystem=args.filesystem,
           directory=str(directory), operation=args.operation, rewrite=args.rewrite,
           remount=args.remount, observers=args.observers, snapshot=args.snapshot,
           no_fault=args.no_fault)
    loop = command("losetup", "--find", "--show", str(image))
    mapped = False
    mounted = False
    faulty = False
    fd = -1
    observers: list[int] = []

    def table(fail: bool) -> None:
        command("dmsetup", "suspend", "--nolockfs", name)
        specification = f"0 1048576 flakey {loop} 0 "
        specification += "0 3600 1 error_writes" if fail else "3600 0"
        command("dmsetup", "load", name, "--table", specification)
        command("dmsetup", "resume", name)

    try:
        command("dmsetup", "create", name, "--table",
                f"0 1048576 flakey {loop} 0 3600 0")
        mapped = True
        device = "/dev/mapper/" + name
        command("mkfs." + args.filesystem, "-f" if args.filesystem != "ext4" else "-F", device)
        command("mount", device, str(mount))
        mounted = True
        if args.snapshot:
            command("btrfs", "subvolume", "create", str(source_directory))
        fd = os.open(payload, os.O_CREAT | os.O_EXCL | os.O_RDWR, 0o600)
        assert os.pwrite(fd, b"A" * 4096, 0) == 4096
        os.fsync(fd)
        directory_fd = os.open(source_directory, os.O_RDONLY | os.O_DIRECTORY)
        try:
            os.fsync(directory_fd)
        finally:
            os.close(directory_fd)
        command("sync")
        read(fd, "baseline")
        if args.observers:
            observers = [os.dup(fd), os.open(payload, os.O_RDWR)]
        faulty = not args.no_fault
        table(faulty)
        try:
            report(args.operation, written=os.pwrite(fd, b"B" * 4096, offset))
        except OSError as error:
            report(args.operation, errno=error.errno, message=str(error))
        sync(fd, "fsync_no_fault" if args.no_fault else "fsync_fault_active")
        table(False)
        faulty = False
        if args.observers:
            sync(observers[0], "fsync_dup_after_original_error")
            sync(observers[1], "fsync_independent_after_original_error")
            sync(observers[1], "fsync_independent_retry")
            reopened = os.open(payload, os.O_RDWR)
            try:
                sync(reopened, "fsync_new_open_after_observed_error")
            finally:
                os.close(reopened)
            for observer in observers:
                os.close(observer)
            observers.clear()
        sync(fd, "fsync_after_heal")
        read(fd, "cached_read", offset)
        if args.snapshot:
            command("btrfs", "subvolume", "snapshot", "-r",
                    str(source_directory), str(mount / "snapshot"))
            read(fd, "source_after_snapshot", offset)
            snapshot_fd = os.open(mount / "snapshot" / "payload", os.O_RDONLY)
            try:
                read(snapshot_fd, "snapshot_read", offset)
            finally:
                os.close(snapshot_fd)
        try:
            os.posix_fadvise(fd, offset, 4096, os.POSIX_FADV_DONTNEED)
            report("fadvise_dontneed", result=0)
        except OSError as error:
            report("fadvise_dontneed", errno=error.errno)
        read(fd, "read_after_dontneed", offset)
        if args.remount:
            os.close(fd)
            fd = -1
            command("umount", str(mount))
            mounted = False
            command("mount", device, str(mount))
            mounted = True
            fd = os.open(payload, os.O_RDWR)
            read(fd, "read_after_clean_remount", offset)
            if args.operation == "append":
                read(fd, "prefix_after_failure_remount")
        if args.rewrite:
            try:
                report("rewrite", written=os.pwrite(fd, b"B" * 4096, offset))
            except OSError as error:
                report("rewrite", errno=error.errno, message=str(error))
            sync(fd, "fsync_after_rewrite")
            try:
                os.posix_fadvise(fd, offset, 4096, os.POSIX_FADV_DONTNEED)
            except OSError as error:
                report("rewrite_fadvise", errno=error.errno)
            read(fd, "read_rewrite_after_dontneed", offset)
            if args.remount:
                os.close(fd)
                fd = -1
                command("umount", str(mount))
                mounted = False
                command("mount", device, str(mount))
                mounted = True
                fd = os.open(payload, os.O_RDWR)
                read(fd, "read_rewrite_after_clean_remount", offset)
                if args.operation == "append":
                    read(fd, "prefix_after_rewrite_remount")
        report("mounts", text=Path("/proc/mounts").read_text())
        command("dmesg")
    finally:
        if faulty:
            table(False)
        for observer in observers:
            os.close(observer)
        if fd >= 0:
            os.close(fd)
        if mounted:
            command("umount", str(mount))
        if mapped:
            command("dmsetup", "remove", name)
        command("losetup", "-d", loop)
        if args.keep_image:
            report("preserved_image", path=str(image))
        else:
            # Detached successfully above; delete only this run's fresh image.
            image.unlink()
            mount.rmdir()
            directory.rmdir()
            report("removed_image", path=str(image))


if __name__ == "__main__":
    main()
