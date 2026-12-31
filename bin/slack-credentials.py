"""Save Slack credentials read from standard input into pass; never print secrets."""

import json
import subprocess
import sys


class CredentialError(Exception):
    """Credentials could not be saved; the message holds no secret."""


def replace_fields(text, updates):
    """Return the entry TEXT with the fields of UPDATES set, everything else kept."""
    lines = text.splitlines()
    if not lines:
        raise CredentialError("Empty password-store entry; credentials were not saved")
    for field, value in updates.items():
        matches = [i for i, line in enumerate(lines[1:], 1) if line.startswith(field + ":")]
        if len(matches) > 1:
            raise CredentialError("Duplicate password-store field; credentials were not saved")
        if matches:
            lines[matches[0]] = field + ": " + value
        else:
            lines.append(field + ": " + value)
    return "\n".join(lines) + "\n"


def run_pass(executable, args, text=None):
    """Return what pass prints when run with ARGS and TEXT on its standard input."""
    try:
        result = subprocess.run(
            [executable, *args], input=text, text=True, capture_output=True, timeout=60, check=False
        )
    except subprocess.TimeoutExpired:
        raise CredentialError("Password-store timed out; check GPG unlock") from None
    if result.returncode:
        raise CredentialError("Password-store operation failed; check GPG unlock")
    return result.stdout


def save_fields(executable, fields):
    """Set the FIELDS of each entry, or put every entry back when a write fails."""
    originals = {entry: run_pass(executable, ["show", entry]) for entry in fields}
    changes = {entry: replace_fields(originals[entry], fields[entry]) for entry in fields}
    attempted = []
    try:
        for entry, text in changes.items():
            attempted.append(entry)
            run_pass(executable, ["insert", "--multiline", "--force", entry], text)
    except CredentialError:
        failed = []
        for entry in reversed(attempted):
            try:
                run_pass(executable, ["insert", "--multiline", "--force", entry], originals[entry])
            except CredentialError:
                failed.append(entry)
        if failed:
            message = "Password-store write and rollback failed; inspect " + " and ".join(failed)
            raise CredentialError(message) from None
        raise


def main():
    """Save the credentials of the JSON request on standard input with the pass program named."""
    request = json.load(sys.stdin)
    entry, token, cookie = request.get("entry"), request.get("token"), request.get("cookie")
    if not (entry and token and cookie):
        raise CredentialError("Incomplete credentials; nothing was saved")
    fields = {entry: {"token": token}}
    if request.get("enterprise_token"):
        fields[entry]["enterprise-token"] = request["enterprise_token"]
    fields.setdefault(request.get("session_entry") or entry, {})["cookie"] = cookie
    save_fields(sys.argv[1], fields)
    print("Credentials saved")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except CredentialError as error:
        print(str(error))
        sys.exit(1)
    except (OSError, ValueError):
        print("Could not read the credentials or run pass")
        sys.exit(1)
    except Exception:  # noqa: BLE001 - a traceback could show a secret
        print("Unexpected failure; credentials were not displayed")
        sys.exit(1)
