import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def git(*args):
    return subprocess.run(
        ["git", *args], cwd=ROOT, check=True, capture_output=True, text=True
    ).stdout.strip()


def bash():
    if sys.platform != "win32":
        return "bash"
    return str(Path(git("--exec-path")).parents[2] / "usr" / "bin" / "bash.exe")


def dev(*args):
    subprocess.run([bash(), "scripts/dev", *args], cwd=ROOT, check=True)


def inputs():
    return (
        Path(git("rev-parse", "--path-format=absolute", "--git-common-dir")).parent
        / "bench"
    )


def prepare(size):
    dev("build", "--release")
    dev("data", size)
    programs = ROOT / "_build" / "bench"
    programs.mkdir(parents=True, exist_ok=True)
    for kind in ("csv", "parquet"):
        shutil.copyfile(inputs() / f"{size}-{kind}.rp", programs / f"{kind}.rp")
    groups = programs / "groups.rp"
    groups.write_text(
        f'let trips = read_parquet("{(inputs() / f"{size}.parquet").as_posix()}")\n'
        "let counts = trips |> mutate(group = id % 20000) |> summarize(rows = n(), by = group)\n",
        encoding="utf-8",
    )
    rupam = str(ROOT / "_build" / "install" / "default" / "bin" / "rupam")
    for command in (["lock"], ["compile", "--output", str(programs / "groups.R")]):
        subprocess.run(
            [rupam, *command, "--target", "r-dplyr", str(groups)],
            cwd=programs,
            check=True,
            stdout=subprocess.DEVNULL,
        )


def evict_windows(path):
    import ctypes
    from ctypes import wintypes

    kernel32 = ctypes.WinDLL("kernel32", use_last_error=True)
    kernel32.CreateFileW.restype = wintypes.HANDLE
    kernel32.CreateFileW.argtypes = [
        wintypes.LPCWSTR,
        wintypes.DWORD,
        wintypes.DWORD,
        wintypes.LPVOID,
        wintypes.DWORD,
        wintypes.DWORD,
        wintypes.HANDLE,
    ]
    generic_read = 0x80000000
    share_all = 0x1 | 0x2 | 0x4
    open_existing = 3
    no_buffering = 0x20000000
    handle = kernel32.CreateFileW(
        str(path), generic_read, share_all, None, open_existing, no_buffering, None
    )
    if handle == wintypes.HANDLE(-1).value:
        raise ctypes.WinError(ctypes.get_last_error())
    kernel32.CloseHandle(handle)


def evict_linux(path):
    fd = os.open(path, os.O_RDONLY)
    try:
        os.posix_fadvise(fd, 0, 0, os.POSIX_FADV_DONTNEED)
    finally:
        os.close(fd)


def evict(path):
    path = Path(path).resolve()
    if sys.platform == "win32":
        evict_windows(path)
    elif sys.platform == "darwin":
        subprocess.run(["sudo", "--non-interactive", "purge"], check=True)
    else:
        evict_linux(path)


def evict_input(size, kind):
    evict(inputs() / f"{size}.{kind}")


def bind_first_rows():
    rupam = ROOT / "_build" / "install" / "default" / "bin" / "rupam"
    program = ROOT / "_build" / "bench" / "parquet.rp"
    subprocess.run(
        [str(rupam), "repl", "--target", "python-polars", str(program)],
        input="trips\n",
        text=True,
        encoding="utf-8",
        stdout=subprocess.DEVNULL,
        check=True,
    )


COMMANDS = {
    "prepare": prepare,
    "bind-first-rows": bind_first_rows,
    "evict-input": evict_input,
}

if len(sys.argv) < 2 or sys.argv[1] not in COMMANDS:
    sys.exit(
        "usage: bench.py prepare SIZE | evict-input SIZE csv|parquet | bind-first-rows"
    )
COMMANDS[sys.argv[1]](*sys.argv[2:])
