"""Tests of bin/slack-credentials.py, without pass and without real credentials."""

import importlib.util
import io
import json
import subprocess
import unittest
from pathlib import Path
from unittest.mock import patch

PROGRAM = Path(__file__).resolve().parents[1] / "bin" / "slack-credentials.py"
spec = importlib.util.spec_from_file_location("slack_credentials", PROGRAM)
credentials = importlib.util.module_from_spec(spec)
spec.loader.exec_module(credentials)


class CredentialTests(unittest.TestCase):
    def run_main(self, request):
        with (
            patch.object(credentials.sys, "argv", ["slack-credentials.py", "pass"]),
            patch.object(credentials.sys, "stdin", io.StringIO(json.dumps(request))),
            patch.object(credentials, "save_fields") as save,
            patch("builtins.print"),
        ):
            result = credentials.main()
        return result, save

    def test_other_fields_are_kept(self):
        original = "password\ntoken: old\nnotes: keep\n"
        self.assertEqual(
            credentials.replace_fields(original, {"token": "new", "enterprise-token": "ent"}),
            "password\ntoken: new\nnotes: keep\nenterprise-token: ent\n",
        )
        for entry in ("", "password\ntoken: one\ntoken: two\n"):
            with self.assertRaises(credentials.CredentialError):
                credentials.replace_fields(entry, {"token": "new"})

    def test_a_failed_write_restores_every_entry(self):
        stored = {
            "workspace": "password\ntoken: old\nnotes: retain\n",
            "session": "password\ncookie: old-cookie\n",
        }
        originals = stored.copy()
        calls = []

        def run(command, **kwargs):
            calls.append(command)
            key = command[-1]
            if command[1] == "show":
                return subprocess.CompletedProcess(command, 0, stored[key], "")
            text = kwargs["input"]
            self.assertNotIn("new-token", " ".join(command))
            stored[key] = text
            failed = key == "session" and "new-cookie" in text
            return subprocess.CompletedProcess(command, 1 if failed else 0, "", "private error")

        fields = {"workspace": {"token": "new-token"}, "session": {"cookie": "new-cookie"}}
        with (
            patch.object(credentials.subprocess, "run", run),
            self.assertRaises(credentials.CredentialError) as raised,
        ):
            credentials.save_fields("pass", fields)
        self.assertNotIn("private error", str(raised.exception))
        self.assertEqual(stored, originals)
        self.assertEqual(len(calls), 6)

    def test_the_cookie_goes_to_the_session_entry(self):
        request = {"entry": "workspace", "session_entry": "session", "token": "t", "cookie": "c"}
        result, save = self.run_main(request | {"enterprise_token": "e"})
        self.assertEqual(result, 0)
        fields = {"workspace": {"token": "t", "enterprise-token": "e"}, "session": {"cookie": "c"}}
        save.assert_called_once_with("pass", fields)
        _, save = self.run_main(request | {"session_entry": None, "enterprise_token": None})
        save.assert_called_once_with("pass", {"workspace": {"token": "t", "cookie": "c"}})

    def test_incomplete_credentials_are_not_saved(self):
        with self.assertRaises(credentials.CredentialError):
            self.run_main({"entry": "workspace", "token": "", "cookie": "c"})


if __name__ == "__main__":
    unittest.main()
