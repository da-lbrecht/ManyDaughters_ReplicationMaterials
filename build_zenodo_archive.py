import datetime as dt
import os
import pathlib
import queue
import re
import subprocess
import threading
import time
import zipfile

REPO = pathlib.Path(__file__).resolve().parent
LFS_OBJECTS = REPO / ".git" / "lfs" / "objects"
PART = REPO / "ManyDaughters_ReplicationMaterials_zenodo.zip.part"
FINAL = REPO / "ManyDaughters_ReplicationMaterials_zenodo.zip"
LOG = REPO / "zenodo-archive-progress.log"
PREFIX = "ManyDaughters_ReplicationMaterials/"
POINTER_RE = re.compile(rb"\Aversion https://git-lfs\.github\.com/spec/v1\r?\noid sha256:([0-9a-f]{64})\r?\nsize ([0-9]+)\r?\n?\Z")

def log(message):
    line = f"{dt.datetime.now().astimezone().isoformat(timespec='seconds')} {message}"
    with LOG.open("a", encoding="utf-8") as handle:
        handle.write(line + "\n")
    print(line, flush=True)

def git(*args, text=False):
    return subprocess.check_output(["git", "-C", str(REPO), *args], text=text)

def parse_index():
    records = []
    for record in git("ls-files", "-s", "-z").split(b"\0"):
        if not record:
            continue
        metadata, path = record.split(b"\t", 1)
        mode, oid, stage = metadata.split(b" ")
        if stage != b"0":
            raise RuntimeError(f"Unmerged index entry: {path!r}")
        records.append((oid.decode("ascii"), os.fsdecode(path), mode.decode("ascii")))
    return records

def feed_oids(proc, records, errors):
    try:
        for oid, _, _ in records:
            proc.stdin.write(oid.encode("ascii") + b"\n")
        proc.stdin.close()
    except BaseException as exc:
        errors.put(exc)

def read_blob(proc):
    header = proc.stdout.readline()
    if not header:
        raise EOFError("git cat-file ended unexpectedly")
    fields = header.rstrip(b"\n").split()
    if len(fields) != 3 or fields[1] != b"blob":
        raise RuntimeError(f"Unexpected cat-file response: {header!r}")
    size = int(fields[2])
    data = proc.stdout.read(size)
    if len(data) != size or proc.stdout.read(1) != b"\n":
        raise EOFError("Truncated git cat-file response")
    return data

def zip_info(path, mode, timestamp):
    info = zipfile.ZipInfo(PREFIX + path.replace("\\", "/"), timestamp)
    info.compress_type = zipfile.ZIP_DEFLATED
    info.create_system = 3
    info.external_attr = ((0o755 if mode == "100755" else 0o644) & 0xFFFF) << 16
    return info

def main():
    LOG.write_text("", encoding="utf-8")
    if PART.exists() or FINAL.exists():
        raise RuntimeError("Refusing to overwrite an existing complete or partial output archive")
    commit = git("rev-parse", "HEAD", text=True).strip()
    commit_time = int(git("show", "-s", "--format=%ct", "HEAD", text=True).strip())
    stamp = dt.datetime.fromtimestamp(commit_time).timetuple()[:6]
    records = parse_index()
    total = len(records)
    log(f"START commit={commit} entries={total} output={PART.name}")
    proc = subprocess.Popen(["git", "-C", str(REPO), "cat-file", "--batch"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    errors = queue.Queue()
    writer = threading.Thread(target=feed_oids, args=(proc, records, errors), daemon=True)
    writer.start()
    started = time.monotonic()
    lfs_count = 0
    source_bytes = 0
    try:
        with zipfile.ZipFile(PART, "w", allowZip64=True, compresslevel=6) as archive:
            for number, (_, path, mode) in enumerate(records, 1):
                blob = read_blob(proc)
                match = POINTER_RE.match(blob)
                info = zip_info(path, mode, stamp)
                if match:
                    oid = match.group(1).decode("ascii")
                    expected_size = int(match.group(2))
                    source = LFS_OBJECTS / oid[:2] / oid[2:4] / oid
                    actual_size = source.stat().st_size
                    if actual_size != expected_size:
                        raise RuntimeError(f"LFS size mismatch for {path}: expected {expected_size}, got {actual_size}")
                    archive.write(source, info.filename)
                    lfs_count += 1
                    source_bytes += actual_size
                else:
                    archive.writestr(info, blob)
                    source_bytes += len(blob)
                if number % 1000 == 0 or number == total:
                    elapsed = time.monotonic() - started
                    rate = number / elapsed
                    eta = (total - number) / rate if rate else 0
                    log(f"PROGRESS {number}/{total} ({number/total:.1%}) lfs={lfs_count} input_gib={source_bytes/(1024**3):.3f} output_mib={PART.stat().st_size/(1024**2):.1f} rate={rate:.1f}_entries/s eta={dt.timedelta(seconds=int(eta))}")
    except BaseException:
        proc.kill()
        raise
    finally:
        writer.join(timeout=5)
    if not errors.empty():
        raise errors.get()
    stderr = proc.stderr.read().decode(errors="replace")
    if proc.wait():
        raise RuntimeError(f"git cat-file failed: {stderr}")
    os.replace(PART, FINAL)
    with zipfile.ZipFile(FINAL, "r") as check:
        final_entries = len(check.infolist())
    if final_entries != total:
        raise RuntimeError(f"Archive entry-count mismatch: expected {total}, got {final_entries}")
    elapsed = time.monotonic() - started
    log(f"COMPLETE entries={total} lfs={lfs_count} input_gib={source_bytes/(1024**3):.3f} output_gib={FINAL.stat().st_size/(1024**3):.3f} elapsed={dt.timedelta(seconds=int(elapsed))} file={FINAL.name}")

if __name__ == "__main__":
    try:
        main()
    except BaseException as exc:
        log(f"FAILED {type(exc).__name__}: {exc}")
        raise
