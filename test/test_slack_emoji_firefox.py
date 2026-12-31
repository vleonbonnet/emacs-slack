"""Tests of bin/slack-emoji-firefox.py on cache entries they build, never a real cache."""

import importlib.util
import struct
import tempfile
import unittest
from pathlib import Path

PROGRAM = Path(__file__).resolve().parents[1] / "bin" / "slack-emoji-firefox.py"
spec = importlib.util.spec_from_file_location("slack_emoji_firefox", PROGRAM)
reader = importlib.util.module_from_spec(spec)
spec.loader.exec_module(reader)

PNG = b"\x89PNG\r\n\x1a\n" + b"\0" * 24
URL = "https://emoji.slack-edge.com/T99999/checked/0123abcd.png"


def entry(url, body, head=None, key_prefix="a,"):
    """Return the bytes of a cache entry of URL holding BODY, answered with HEAD."""
    head = (
        head
        or f"HTTP/2 200 \r\ncontent-type: image/png\r\ncontent-length: {len(body)}\r\n"
    )
    key = (key_prefix + ":" + url).encode()
    chunks = (len(body) + reader.CHUNK - 1) // reader.CHUNK
    meta = (
        struct.pack(">I", 0)
        + b"\0\0" * chunks
        + struct.pack(">8I", 3, 1, 0, 0, 0, 0, len(key), 0)
        + key
        + b"\0"
        + b"request-method\0GET\0response-head\0"
        + head.encode()
        + b"\0"
    )
    return body + meta + struct.pack(">I", len(body))


class ReaderTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.cache = Path(self.tmp.name) / "entries"
        self.cache.mkdir()
        self.out = Path(self.tmp.name) / "emoji"
        self.out.mkdir()

    def tearDown(self):
        self.tmp.cleanup()

    def copy(self, urls):
        wanted = {url: self.out / f"{index}.png" for index, url in enumerate(urls)}
        return list(reader.copy_images(dict(wanted), [self.cache])), wanted

    def test_complete_image_copied(self):
        (self.cache / "A1").write_bytes(
            entry(URL, PNG, key_prefix="O^partitionKey=%28https%2Cslack.com%29,a,")
        )
        copied, wanted = self.copy([URL])
        self.assertEqual(copied, [URL])
        self.assertEqual(wanted[URL].read_bytes(), PNG)
        self.assertEqual(list(self.out.glob("*.part")), [])

    def test_incomplete_or_other_entries_skipped(self):
        other = "https://emoji.slack-edge.com/T99999/other/4567.png"
        (self.cache / "B1").write_bytes(
            entry(URL, PNG[:20], f"HTTP/2 200 \r\ncontent-length: {len(PNG)}\r\n")
        )
        (self.cache / "B2").write_bytes(
            entry(URL, PNG, "HTTP/2 200 \r\ncontent-encoding: gzip\r\n")
        )
        (self.cache / "B3").write_bytes(entry(URL, PNG, "HTTP/2 404 \r\n"))
        (self.cache / "B4").write_bytes(
            entry(URL, b"<html>not an image</html>", "HTTP/2 200 \r\n")
        )
        (self.cache / "B5").write_bytes(entry(other, PNG))
        (self.cache / "B6").write_bytes(b"\0\0")
        copied, wanted = self.copy([URL])
        self.assertEqual(copied, [])
        self.assertFalse(wanted[URL].exists())

    def test_unwritable_target_skipped(self):
        other = "https://emoji.slack-edge.com/T99999/other/4567.png"
        (self.cache / "D1").write_bytes(entry(URL, PNG))
        (self.cache / "D2").write_bytes(entry(other, PNG))
        wanted = {URL: self.out / "missing" / "0.png", other: self.out / "1.png"}
        copied = list(reader.copy_images(dict(wanted), [self.cache]))
        self.assertEqual(copied, [other])
        self.assertEqual(wanted[other].read_bytes(), PNG)

    def test_saved_image_kept(self):
        (self.cache / "C1").write_bytes(entry(URL, PNG))
        target = self.out / "0.png"
        target.write_bytes(b"kept")
        copied, _ = self.copy([URL])
        self.assertEqual(copied, [])
        self.assertEqual(target.read_bytes(), b"kept")


if __name__ == "__main__":
    unittest.main()
