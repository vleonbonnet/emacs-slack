"""Copy Slack emoji images out of Firefox's HTTP cache; reads local files only.

Reads a JSON array of [url, file] pairs on standard input.  Prints "+ URL" for
each image copied, "! URL: reason" for each that could not be written, then a
summary line starting with "= ".  FIREFOX_CACHE names one cache2/entries
directory to read instead of that of every profile.

A cache entry is a file with the body, then metadata: hashes, a header, the key
ending with the URL, and the head of the response.  Its last four bytes tell
where the metadata starts.
"""

import json
import os
import re
import struct
import sys
from pathlib import Path

CHUNK = 256 * 1024
MAGIC = (b"\x89PNG\r\n\x1a\n", b"GIF87a", b"GIF89a", b"\xff\xd8\xff")
KEY_URL = re.compile(r":(https://\S+)\Z")


def cache_directories():
    if os.environ.get("FIREFOX_CACHE"):
        return [Path(os.environ["FIREFOX_CACHE"]).expanduser()]
    home = Path.home()
    roots = [
        home / "Library/Caches/Firefox/Profiles",
        home / ".cache/mozilla/firefox",
        home / "snap/firefox/common/.cache/mozilla/firefox",
    ]
    if os.environ.get("LOCALAPPDATA"):
        roots.append(Path(os.environ["LOCALAPPDATA"]) / "Mozilla/Firefox/Profiles")
    return [
        entries
        for root in roots
        if root.is_dir()
        for entries in sorted(root.glob("*/cache2/entries"))
    ]


def read_entry(path):
    """Return the URL, body size and metadata elements of the cache entry at PATH, or None."""
    with open(path, "rb") as entry:
        entry.seek(0, os.SEEK_END)
        size = entry.tell()
        if size < 4:
            return None
        entry.seek(size - 4)
        offset = struct.unpack(">I", entry.read(4))[0]
        if offset > size - 4:
            return None
        entry.seek(offset)
        meta = entry.read(size - 4 - offset)
    header = 4 + 2 * ((offset + CHUNK - 1) // CHUNK)
    if len(meta) < header + 28:
        return None
    (version,) = struct.unpack(">I", meta[header : header + 4])
    (key_size,) = struct.unpack(">I", meta[header + 24 : header + 28])
    start = header + (32 if version >= 2 else 28)
    key = meta[start : start + key_size].decode("utf-8", "replace")
    match = KEY_URL.search(key)
    if not match:
        return None
    fields = meta[start + key_size + 1 :].split(b"\0")
    return match.group(1), offset, dict(zip(fields[0::2], fields[1::2]))


def complete(size, elements):
    """Whether a body of SIZE bytes is the whole, unencoded answer of a 200 response."""
    lines = elements.get(b"response-head", b"").decode("latin-1").split("\r\n")
    if not re.match(r"HTTP/\S+ 200\b", lines[0]):
        return False
    headers = {}
    for line in lines[1:]:
        name, _, value = line.partition(":")
        headers[name.strip().lower()] = value.strip()
    if headers.get("content-encoding", "identity").lower() not in ("", "identity"):
        return False
    length = headers.get("content-length")
    return size > 0 and (length is None or (length.isdigit() and int(length) == size))


def copy_images(wanted, directories):
    """Copy the images of WANTED, a dict of URLs to files, found in DIRECTORIES; yield their URLs."""
    for directory in directories:
        for item in os.scandir(directory):
            if not wanted:
                return
            try:
                found = read_entry(item.path)
            except (OSError, struct.error):
                continue
            if not found or found[0] not in wanted:
                continue
            url, size, elements = found
            target = wanted[url]
            if not complete(size, elements) or target.exists():
                continue
            with open(item.path, "rb") as entry:
                body = entry.read(size)
            if len(body) != size or not body.startswith(MAGIC):
                continue
            partial = target.with_name(target.name + ".part")
            try:
                partial.write_bytes(body)
                os.replace(partial, target)
            except OSError as error:
                print(f"! {url}: {error}", flush=True)
                continue
            del wanted[url]
            yield url


def main():
    wanted = {url: Path(file).expanduser() for url, file in json.load(sys.stdin)}
    directories = cache_directories()
    copied = 0
    for url in copy_images(wanted, directories):
        print("+ " + url, flush=True)
        copied += 1
    print(f"= {copied} copied from {len(directories)} cache directories")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError) as error:
        print(f"= {error}")
        sys.exit(1)
