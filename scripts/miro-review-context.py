"""Supply a verified Emacs PR review to a local agent on prompt submission."""

import json
import os
import re
import sqlite3
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Optional


# Inherit user configuration and discovery limits, but resolve the checkout,
# its refs and its objects from the directory in the prompt event.
REPOSITORY_OVERRIDES = {
    "GIT_DIR", "GIT_COMMON_DIR", "GIT_WORK_TREE", "GIT_IMPLICIT_WORK_TREE",
    "GIT_INDEX_FILE", "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_NAMESPACE", "GIT_GRAFT_FILE", "GIT_SHALLOW_FILE", "GIT_REPLACE_REF_BASE",
}


def git(cwd, *args):
    return subprocess.check_output(
        ["git", "-C", cwd, *args], text=True, stderr=subprocess.DEVNULL, timeout=2,
        env={key: value for key, value in os.environ.items() if key not in REPOSITORY_OVERRIDES},
    ).rstrip("\n")


@dataclass(frozen=True)
class Checkout:
    url: str
    branch: str
    head: str
    diff: Optional[str]

    def describe(self, notice):
        checkout = f"Local branch: {self.branch}" if self.branch else "Detached HEAD"
        lines = [notice, checkout, f"HEAD: {self.head}"]
        if self.diff is not None:
            lines.append(f"Review changes locally: git diff --no-relative {self.diff}")
        return "\n".join(lines)


def review_file(cwd):
    file = Path(git(cwd, "rev-parse", "--absolute-git-dir")) / "miro-review.json"
    if not file.is_file():
        raise ValueError("No saved Emacs review in this worktree.")
    return file


def snapshot(cwd, file):
    """Compare the live checkout with the active PR at the top level of the file."""
    review = json.loads(file.read_text(encoding="utf-8"))
    number, repo = review["number"], review["repo"]
    if type(number) is not int or number < 1:
        raise ValueError("Invalid PR number.")
    if not re.fullmatch(r"[\w.-]+/[\w-]+/[\w.-]+", repo, re.ASCII):
        raise ValueError("Invalid repository.")
    url = f"https://{repo}/pull/{number}"
    if review["url"] != url:
        raise ValueError("PR URL does not match the saved repository and number.")

    saved_branch = review["branch"]
    saved_head = review["current"]["head"]
    base = review["current"]["merge-base"]
    if not isinstance(saved_branch, str) or not saved_branch:
        raise ValueError("Invalid saved branch.")
    if not all(re.fullmatch(r"[0-9a-fA-F]{40}", sha) for sha in (base, saved_head)):
        raise ValueError("Invalid saved commit.")

    branch = git(cwd, "branch", "--show-current")
    head = git(cwd, "rev-parse", "--verify", "HEAD")
    diff = None
    if branch == saved_branch and head == saved_head:
        git(cwd, "cat-file", "-e", f"{base}^{{commit}}")
        diff = f"{base}..{head}"
    return Checkout(url, branch, head, diff)


def notice_for(checkout, git_dir, previous):
    """Return a notice and the PR it refers to, or None to stay quiet.

    PREVIOUS is the last (git_dir, url, diff) for this client and session.
    A NULL diff marks a paused review. Existing rows already store active ranges.
    """
    url = checkout.url
    if previous is None:
        return (f"Current Emacs review: {url}", url) if checkout.diff is not None else None
    old_dir, old_url, old_diff = previous
    if checkout.diff is None:
        if old_dir != git_dir or old_diff is None:
            return None
        return f"Emacs review paused. The previous range for {old_url} no longer describes this checkout.", old_url
    if old_url != url:
        return f"Emacs review switched from {old_url} to {url}.", url
    if old_dir != git_dir:
        return f"Current Emacs review: {url}", url
    if old_diff is None:
        return f"Emacs review resumed: {url}", url
    if old_diff != checkout.diff:
        return f"Emacs review snapshot changed for {url}.", url
    return None


def submit(client, event):
    if event["hook_event_name"] != "UserPromptSubmit":
        return
    session = event["session_id"]
    if not isinstance(session, str) or not session:
        return
    cwd = event["cwd"]
    file = review_file(cwd)
    git_dir = str(file.parent)
    cache = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache") / "miro-review"
    cache.mkdir(mode=0o700, parents=True, exist_ok=True)
    with sqlite3.connect(cache / "prompt-context.sqlite3", timeout=2) as db:
        # Serialize simultaneous submissions for the same client and session.
        db.execute("BEGIN IMMEDIATE")
        db.execute("""CREATE TABLE IF NOT EXISTS notices (
            client TEXT, session TEXT, git_dir TEXT, url TEXT, diff TEXT,
            PRIMARY KEY (client, session))""")
        previous = db.execute(
            "SELECT git_dir, url, diff FROM notices WHERE client = ? AND session = ?",
            (client, session),
        ).fetchone()
        checkout = snapshot(cwd, file)
        change = notice_for(checkout, git_dir, previous)
        if change is None:
            return
        notice, reported_url = change
        output = {"hookEventName": "UserPromptSubmit",
                  "additionalContext": checkout.describe(notice)}
        db.execute("INSERT OR REPLACE INTO notices (client, session, git_dir, url, diff) "
                   "VALUES (?, ?, ?, ?, ?)", (client, session, git_dir, reported_url, checkout.diff))
    # Publish only after the transaction commits; a failed commit can be retried.
    print(json.dumps({"hookSpecificOutput": output}), flush=True)


def main():
    preview = sys.argv[1:] == ["--preview"]
    try:
        if preview:
            cwd = os.getcwd()
            checkout = snapshot(cwd, review_file(cwd))
            if checkout.diff is None:
                title = f"Emacs review paused. The checkout differs from the saved snapshot for {checkout.url}."
            else:
                title = f"Current Emacs review: {checkout.url}"
            print(checkout.describe(title))
        elif sys.argv[1:] in (["codex"], ["claude"]):
            submit(sys.argv[1], json.load(sys.stdin))
    except (OSError, ValueError, KeyError, TypeError, sqlite3.Error, subprocess.SubprocessError) as err:
        # Missing or unreadable review data must let the prompt proceed quietly.
        if preview:
            print(err)


if __name__ == "__main__":
    main()
