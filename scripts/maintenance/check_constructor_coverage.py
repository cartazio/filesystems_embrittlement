"""Author: Carter Schonwald. Mutation checks for closed IR dispatch.

A compile failure is evidence only if the targeted module reports an
incomplete match on the added constructor. Work on scratch copies only.
"""
from pathlib import Path
import re
from shutil import copyfile
import subprocess
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[2]
MODULES = ("ClosedCases", "LocalANF", "LocalANFIndex", "LocalCPS", "ParLet", "CPSIndex", "CPSMachine")
PROBE = "CoverageProbe"


def check(owner, type_head, consumer):
    scratch = ROOT / ".generated"
    scratch.mkdir(exist_ok=True)
    with TemporaryDirectory(dir=scratch) as folder:
        p = Path(folder)
        for module in MODULES:
            name = module + ".hs"
            copyfile(ROOT / "models/reify" / name, p / name)
        args = ["ghc", "-w", "-fforce-recomp", "-fno-code", "-fdiagnostics-color=never",
                "-i", "-i.", consumer + ".hs"]

        def compile_module():
            return subprocess.run(args, cwd=p, capture_output=True, text=True, timeout=45)

        clean = compile_module()
        if clean.returncode:
            raise RuntimeError(clean.stderr)
        source = p / (owner + ".hs")
        text = source.read_text(encoding="utf-8")
        declaration = r"(?m)^(data\s+" + re.escape(type_head) + r"\s*=)"
        modified, count = re.subn(declaration, r"\g<1> " + PROBE + " |", text)
        if count != 1 or PROBE in text:
            raise ValueError(f"expected one fresh mutation site: {owner}.{type_head}")
        source.write_text(modified, encoding="utf-8")
        changed = compile_module()
        messages = re.split(r"(?m)(?=^[^\s]+\.hs:\d+:\d+: error:)", changed.stderr)
        hits = [s for s in messages if s.startswith(consumer + ".hs:")
                and "-Wincomplete-patterns" in s and PROBE in s]
        if changed.returncode == 0 or not hits:
            raise RuntimeError(f"{owner}.{type_head} extension escaped {consumer}:\n{changed.stderr}")
        return len(hits)


def verify():
    return {owner + "." + head: check(owner, head, consumer)
            for owner, head, consumer in
            [("LocalANF", "Atom", "LocalANFIndex"),
             ("LocalCPS", "Atom", "CPSIndex"),
             ("CPSMachine", "Value op v", "CPSMachine")]}


if __name__ == "__main__":
    print(verify())
