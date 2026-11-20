"""Author: Carter Schonwald. Reproduce the pinned lexical language-c repair.

Only generated source/build inputs are written. No global GHC package or Cabal
store entry is replaced. The upstream archive and every reused generated source
are checked by SHA3-256; a locally edited generated tree is never overwritten.
"""
import hashlib
import json
import os
from pathlib import Path
import tarfile

from patch_c_tag_bindings import patch

ROOT = Path(__file__).resolve().parents[2]
ARCHIVE_HASH = "d65cf8f9995ba5d7382084207317aa766d1b5c7864d7af91ba57611cceed94f1"
PATCH_SOURCES = ("patch_c_tag_bindings.py", "c_definition_scopes.py",
                 "c_tag_compatibility.py", "c_atomic_qualifiers.py", "prepare_c_frontend.py")


def digest(data):
    return hashlib.sha3_256(data).hexdigest()


def contents(root):
    return {p.relative_to(root).as_posix(): digest(p.read_bytes())
            for p in sorted(root.rglob("*")) if p.is_file()}


def prepare():
    archive = Path(os.environ.get("CABAL_DIR", "C:/cabal")) / (
        "packages/hackage.haskell.org/language-c/0.10.2/language-c-0.10.2.tar.gz")
    blob = archive.read_bytes()
    if digest(blob) != ARCHIVE_HASH:
        raise ValueError("language-c archive hash differs from the inspected source")
    inputs = {name: digest(Path(__file__).with_name(name).read_bytes())
              for name in PATCH_SOURCES}
    key = digest(json.dumps(inputs, sort_keys=True).encode())[:20]
    base = ROOT / ".generated/c-frontend" / key
    source = base / "language-c"
    manifest = base / "source-manifest.json"
    if base.exists():
        saved = json.loads(manifest.read_text(encoding="utf8"))
        if (saved["files"] != contents(source) or saved["inputs"] != inputs
                or saved["patch_sha3"] != digest((base / "lexical.patch").read_bytes())):
            raise ValueError("generated language-c tree changed; preserve and inspect it")
    else:
        draft = base.with_name(base.name + "---draft-v1")
        source_draft = draft / "language-c"
        source_draft.mkdir(parents=True, exist_ok=False)
        with tarfile.open(archive) as tar:
            for member in tar.getmembers():
                parts = Path(member.name).parts
                if not parts or parts[0] != "language-c-0.10.2":
                    raise ValueError("unexpected archive root")
                dest = source_draft.joinpath(*parts[1:]).resolve()
                if dest != source_draft.resolve() and source_draft.resolve() not in dest.parents:
                    raise ValueError("archive member escapes destination")
                if member.isdir():
                    dest.mkdir(parents=True, exist_ok=True)
                elif member.isfile() and member.size < 8000000:
                    dest.parent.mkdir(parents=True, exist_ok=True)
                    with tar.extractfile(member) as stream:
                        dest.write_bytes(stream.read())
                else:
                    raise ValueError("unexpected archive member kind or size")
        changes = patch(source_draft)
        (draft / "lexical.patch").write_text(changes, encoding="utf8")
        record = dict(author="Carter Schonwald", upstream_sha3=ARCHIVE_HASH,
                      inputs=inputs, files=contents(source_draft),
                      patch_sha3=digest((draft / "lexical.patch").read_bytes()))
        (draft / manifest.name).write_text(json.dumps(record, indent=2) + "\n", encoding="utf8")
        # Destination is new, content-addressed, and under ignored scratch.
        os.rename(draft, base)
    project = base / "cabal.project"
    text = 'packages: "{}" "{}"\noptimization: False\njobs: 1\n'.format(
        (ROOT / "models/append").as_posix(), source.as_posix())
    if project.exists():
        if project.read_text(encoding="utf8") != text:
            raise ValueError("generated Cabal project changed")
    else:
        project.write_text(text, encoding="utf8")
    return project


def provenance(project):
    manifest = project.parent / "source-manifest.json"
    record = json.loads(manifest.read_text(encoding="utf8"))
    return dict(source_key=project.parent.name, manifest_sha3=digest(manifest.read_bytes()),
                upstream_sha3=record["upstream_sha3"], patch_sha3=record["patch_sha3"])


if __name__ == "__main__":
    print(prepare())
