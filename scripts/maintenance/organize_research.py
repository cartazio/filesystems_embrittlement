"""Author: Carter Schonwald. Checked, lossless migration of the original layout."""

import argparse
import hashlib
import json
from pathlib import Path


def destination(name: str) -> str:
    notes = {
        "Findings.txt": "flush-protocol.txt",
        "NamespaceFindings.txt": "namespace.txt",
        "PublicationFindings.txt": "log-publication.txt",
        "NVMeFindings.txt": "storage-and-kernel-investigation.txt",
        "RetrySemantics.txt": "writeback-retry.txt",
    }
    if name in notes:
        return "notes/" + notes[name]
    if name == "ResearchCheckpoint.md":
        return "archive/checkpoints/2026-11-08.md"
    if name.endswith(".zip"):
        return "archive/bundles/" + name
    if name.endswith("---before-whpx") or name == "reproduce-790.sh":
        return "archive/earlier-experiments/" + name
    if name == "probe_writeback.py" or name == "Start-FsGuest.ps1":
        return "scripts/guest/" + name
    if name.endswith(".ps1"):
        return "scripts/windows/" + name
    if name.startswith("identify-"):
        return "evidence/nvme/" + name
    if name.startswith("guest-"):
        return "evidence/guest/" + name
    group = ""
    if name.startswith(("Writeback", "CacheAfter")):
        group = "writeback"
    elif name.startswith(("Namespace", "Ancestor")):
        group = "namespace"
    elif name.startswith(("Publication", "LogPublication")):
        group = "publication"
    elif name.startswith(("Coverage", "LogCoverage")):
        group = "coverage"
    elif name.startswith(("Flush", "Plain", "Preflush", "Fua")):
        group = "flush"
    if not group:
        raise ValueError("Unclassified file: " + name)
    base = "evidence/model-checks/" if name.endswith(".log") else "models/"
    return base + group + "/" + name


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--apply", action="store_true")
    args = parser.parse_args()
    root = Path(__file__).resolve().parents[2]
    old = root / "verification"
    manifest = root / "archive/layout-2026-11-08.json"
    if manifest.exists():
        raise RuntimeError("Migration already recorded; refusing to overwrite")
    entries: list[dict[str, str]] = []
    for source in sorted(old.rglob("*")):
        if not source.is_file():
            continue
        relative = source.relative_to(old)
        target = ("archive/checker-state/" + relative.relative_to("states").as_posix()
                  if relative.parts[0] == "states" else destination(source.name))
        resolved = (root / target).resolve()
        if not source.resolve().is_relative_to(root) or not resolved.is_relative_to(root):
            raise RuntimeError("Path escapes research repository")
        if resolved.exists():
            raise FileExistsError(resolved)
        entries.append({"source": source.relative_to(root).as_posix(),
                        "destination": target,
                        "sha3_256": hashlib.sha3_256(source.read_bytes()).hexdigest()})
    if len({item["destination"] for item in entries}) != len(entries):
        raise RuntimeError("Destination collision")
    print(json.dumps(entries, indent=2))
    if not args.apply:
        return
    for item in entries:
        source, target = root / item["source"], root / item["destination"]
        target.parent.mkdir(parents=True, exist_ok=True)
        source.rename(target)
        if hashlib.sha3_256(target.read_bytes()).hexdigest() != item["sha3_256"]:
            raise RuntimeError("Content changed during move: " + str(target))
    for folder in sorted(old.rglob("*"), key=lambda p: len(p.parts), reverse=True):
        if folder.is_dir():
            folder.rmdir()  # Only empty directories; never recursive deletion.
    old.rmdir()
    manifest.parent.mkdir(parents=True, exist_ok=True)
    manifest.write_text(json.dumps(entries, indent=2) + "\n", encoding="utf-8")
    print("Verified lossless moves:", len(entries))


if __name__ == "__main__":
    main()
