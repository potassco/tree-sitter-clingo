#!/usr/bin/env python3
"""
Maintenance tasks for tree-sitter-clingo.

Usage:
    scripts/maintain.py bump VERSION   set the version everywhere
    scripts/maintain.py update         update dependencies and run the tests
    scripts/maintain.py check          run the pre-release checks
    scripts/maintain.py check --remote also run the publish workflow on GitHub
                                       (builds everything, publishes nothing)

Requires node/npm, cargo, go, and python >= 3.11. The remote check needs gh.
"""

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import tomllib
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
GENERATED = ["src/parser.c", "src/grammar.json", "src/node-types.json"]


class CheckError(Exception):
    pass


def info(msg: str) -> None:
    print(f"\n\033[1m==> {msg}\033[0m", flush=True)


def run(*cmd: str, capture: bool = False, check: bool = True, cwd: Path = ROOT) -> str:
    if not capture:
        print("+ " + " ".join(cmd), flush=True)
    res = subprocess.run(cmd, cwd=cwd, check=False, text=True, capture_output=capture)
    if check and res.returncode != 0:
        if capture:
            sys.stderr.write(res.stdout + res.stderr)
        raise CheckError(f"command failed: {' '.join(cmd)}")
    return res.stdout if capture else ""


def read(path: str) -> str:
    return (ROOT / path).read_text()


def fetch_json(url: str) -> dict:
    req = urllib.request.Request(
        url, headers={"User-Agent": "tree-sitter-clingo-maintain"}
    )
    with urllib.request.urlopen(req, timeout=30) as resp:
        return json.load(resp)


def parse_version(version: str) -> tuple[int, ...]:
    return tuple(int(x) for x in version.split("."))


# helpers


def regenerate() -> None:
    run("npx", "tree-sitter", "generate")


def allowed_script_packages() -> list[str]:
    """Names of packages whose install scripts are approved in package.json."""
    allow = json.loads(read("package.json")).get("allowScripts", {})
    return sorted({re.sub(r"(?<=.)@.*$", "", key) for key in allow})


def approve_install_scripts(names: list[str]) -> None:
    """Re-approve install scripts after version changes (keys contain versions)."""
    if names:
        run("npm", "install-scripts", "approve", *names)
        run("npm", "rebuild", *names)


def fix_go_directive() -> None:
    """`go get` may write `go 1.23`, which older toolchains cannot download."""
    path = ROOT / "go.mod"
    text = path.read_text()
    fixed = re.sub(r"^go (\d+\.\d+)$", r"go \1.0", text, flags=re.M)
    if fixed != text:
        path.write_text(fixed)


def build_node_binding() -> None:
    """Rebuild the Node binding so that the tests use the current parser."""
    for name in ("build", "prebuilds"):
        shutil.rmtree(ROOT / name, ignore_errors=True)
    # npm puts its bundled node-gyp on PATH for scripts
    run("npm", "run", "install")


# commands


def cmd_bump(args: argparse.Namespace) -> None:
    version = args.version
    if not re.fullmatch(r"\d+\.\d+\.\d+", version):
        raise CheckError("version must be in the format x.y.z")
    info(f"Bumping version to {version}")
    run("npx", "tree-sitter", "version", version)
    run("npm", "install", "--package-lock-only")
    run("cargo", "update", "--workspace")
    regenerate()
    check_versions()
    print(f"\nVersion is now {version}. Review with `git diff` and commit.")


def cmd_update(args: argparse.Namespace) -> None:
    info("Updating npm dependencies")
    approved = allowed_script_packages()
    outdated = json.loads(
        run("npm", "outdated", "--json", capture=True, check=False) or "{}"
    )
    pkg = json.loads(read("package.json"))
    for name, data in sorted(outdated.items()):
        latest = data.get("latest")
        if not latest or latest == data.get("current"):
            continue
        if name in pkg.get("devDependencies", {}):
            run("npm", "install", "--save-dev", f"{name}@^{latest}")
        elif name in pkg.get("dependencies", {}):
            run("npm", "install", "--save", f"{name}@^{latest}")
    run("npm", "update")
    approve_install_scripts(approved)

    info("Updating Cargo.lock")
    run("cargo", "update")

    info("Updating Go dependencies")
    run("go", "get", "github.com/tree-sitter/go-tree-sitter@latest")
    fix_go_directive()
    run("go", "mod", "tidy")
    fix_go_directive()

    info("Regenerating parser")
    regenerate()

    run_tests(python=not args.skip_python)
    run("npm", "audit")
    info("Changed files")
    run("git", "status", "--short")
    print("\nAll tests passed. Review with `git diff` and commit.")


def cmd_check(args: argparse.Namespace) -> None:
    version = check_versions()
    check_unpublished(version)
    check_generated()
    run("npm", "audit")
    run_tests(python=not args.skip_python)
    check_git()
    if args.remote:
        check_remote()
    info(f"All checks passed for version {version}")
    if args.remote:
        print(f"Ready to release: git tag v{version} && git push origin v{version}")


# checks


def check_versions() -> str:
    info("Checking versions")
    versions = {
        "package.json": json.loads(read("package.json"))["version"],
        "package-lock.json": json.loads(read("package-lock.json"))["version"],
        "Cargo.toml": tomllib.loads(read("Cargo.toml"))["package"]["version"],
        "Cargo.lock": next(
            p["version"]
            for p in tomllib.loads(read("Cargo.lock"))["package"]
            if p["name"] == "tree-sitter-clingo"
        ),
        "pyproject.toml": tomllib.loads(read("pyproject.toml"))["project"]["version"],
        "tree-sitter.json": json.loads(read("tree-sitter.json"))["metadata"]["version"],
        "Makefile": re.search(r"^VERSION := (\S+)", read("Makefile"), re.M)[1],
        "CMakeLists.txt": re.search(r'VERSION "([^"]+)"', read("CMakeLists.txt"))[1],
        "src/parser.c": ".".join(
            re.search(rf"\.{part}_version = (\d+)", read("src/parser.c"))[1]
            for part in ("major", "minor", "patch")
        ),
    }
    width = max(map(len, versions))
    for file, version in versions.items():
        print(f"  {file:<{width}}  {version}")
    if len(set(versions.values())) != 1:
        raise CheckError("versions differ, run `scripts/maintain.py bump VERSION`")
    return versions["package.json"]


def check_unpublished(version: str) -> None:
    info("Checking published versions")
    published = {
        "npm": fetch_json(
            "https://registry.npmjs.org/@potassco%2ftree-sitter-clingo/latest"
        )["version"],
        "crates.io": fetch_json("https://crates.io/api/v1/crates/tree-sitter-clingo")[
            "crate"
        ]["max_version"],
        "PyPI": fetch_json("https://pypi.org/pypi/tree-sitter-clingo/json")["info"][
            "version"
        ],
    }
    for registry, latest in published.items():
        print(f"  {registry:<10} {latest}")
        if parse_version(version) <= parse_version(latest):
            raise CheckError(
                f"version {version} is not newer than {latest} on {registry}"
            )


def check_generated() -> None:
    info("Checking that the generated parser is up to date")
    digest = lambda: {
        f: hashlib.sha256((ROOT / f).read_bytes()).hexdigest() for f in GENERATED
    }
    before = digest()
    regenerate()
    changed = [f for f, h in digest().items() if before[f] != h]
    if changed:
        raise CheckError(
            f"regenerating changed {', '.join(changed)}, commit the result"
        )


def run_tests(python: bool) -> None:
    info("Running Node tests")
    build_node_binding()
    run("npm", "test")
    info("Running grammar tests")
    run("npx", "tree-sitter", "test")
    info("Running Rust tests")
    run("cargo", "test")
    info("Running Go tests")
    run("go", "test", "-count=1", "./bindings/go/")
    if python:
        info("Running Python tests")
        with tempfile.TemporaryDirectory() as tmp:
            venv = Path(tmp) / "venv"
            run(sys.executable, "-m", "venv", str(venv))
            py = str(venv / "bin" / "python")
            run(py, "-m", "pip", "install", "-q", ".[core]", "pytest")
            run(py, "-m", "pytest", "-q", cwd=ROOT / "bindings" / "python" / "tests")


def check_git() -> None:
    info("Checking git state")
    if run(
        "git", "status", "--porcelain", "--untracked-files=no", capture=True
    ).strip():
        raise CheckError("there are uncommitted changes")
    run("git", "fetch", "-q", "origin")
    branch = run("git", "rev-parse", "--abbrev-ref", "HEAD", capture=True).strip()
    if branch != "main":
        raise CheckError(f"on branch {branch}, releases are made from main")
    local = run("git", "rev-parse", "HEAD", capture=True).strip()
    remote = run("git", "rev-parse", "origin/main", capture=True).strip()
    if local != remote:
        raise CheckError("main is not in sync with origin/main, push or pull first")
    print("  clean and in sync with origin/main")


def check_remote() -> None:
    info("Running the publish workflow without publishing")
    head = run("git", "rev-parse", "HEAD", capture=True).strip()
    run("gh", "workflow", "run", "publish.yml", "--ref", "main")
    run_id = None
    for _ in range(30):
        time.sleep(2)
        runs = json.loads(
            run(
                "gh",
                "run",
                "list",
                "--workflow",
                "publish.yml",
                "--event",
                "workflow_dispatch",
                "--commit",
                head,
                "--limit",
                "1",
                "--json",
                "databaseId,status",
                capture=True,
            )
        )
        if runs and runs[0]["status"] != "completed":
            run_id = str(runs[0]["databaseId"])
            break
    if run_id is None:
        raise CheckError("could not find the started workflow run")
    run("gh", "run", "watch", run_id, "--exit-status", "--interval", "30")


def main() -> None:
    os.chdir(ROOT)
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    sub = parser.add_subparsers(required=True)

    p = sub.add_parser("bump", help="set the version everywhere")
    p.add_argument("version")
    p.set_defaults(func=cmd_bump)

    p = sub.add_parser("update", help="update dependencies and run the tests")
    p.add_argument("--skip-python", action="store_true", help="skip the Python tests")
    p.set_defaults(func=cmd_update)

    p = sub.add_parser("check", help="run the pre-release checks")
    p.add_argument(
        "--remote", action="store_true", help="also run the publish workflow on GitHub"
    )
    p.add_argument("--skip-python", action="store_true", help="skip the Python tests")
    p.set_defaults(func=cmd_check)

    args = parser.parse_args()
    try:
        args.func(args)
    except CheckError as err:
        print(f"\n\033[1;31merror:\033[0m {err}", file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
