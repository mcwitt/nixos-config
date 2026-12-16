"""Behavioral tests for the PreToolUse hook; no commands are executed."""

import json
import os
import subprocess
import sys
import unittest

GUARD = sys.argv.pop(1)
ENV = {**os.environ, "HOME": "/test-home", "profilesDir": "/test-home/.config/s6-env"}


class GuardTests(unittest.TestCase):
    def check_commands(self, commands, expected):
        for command in commands:
            with self.subTest(command=command):
                result = subprocess.run(
                    ["bash", "-euo", "pipefail", GUARD],
                    input=json.dumps({"tool_input": {"command": command}}),
                    text=True,
                    capture_output=True,
                    env=ENV,
                    check=False,
                )
                self.assertEqual(result.returncode, expected, result.stderr)
                if expected == 2:
                    self.assertIn("Use s6-envdir", result.stderr)

    def check_antigravity_commands(self, commands, expected):
        for command in commands:
            with self.subTest(command=command):
                result = subprocess.run(
                    ["bash", "-euo", "pipefail", GUARD],
                    input=json.dumps({
                        "toolCall": {
                            "name": "run_command",
                            "args": {"CommandLine": command},
                        }
                    }),
                    text=True,
                    capture_output=True,
                    env=ENV,
                    check=False,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                output = json.loads(result.stdout)
                self.assertEqual(output["decision"], expected)
                if expected == "deny":
                    self.assertIn("Use s6-envdir", output["reason"])

    def test_blocks_github_commands(self):
        self.check_commands([
            "gh pr create", "  gh api user", "/usr/bin/gh pr list",
            "'gh' api user", '"gh" api user', "g'h' api user",
            "command gh api user", "command -p -- gh api user",
            "GH_PAGER=cat gh pr list", "true && gh pr list",
            "false || gh pr list", "true; gh pr list", "true\ngh pr list",
            "gh pr list | cat", "(gh pr list)", 'echo "$(gh api user)"',
            "cat <(gh api user)", "if true; then gh pr list; fi",
        ], 2)

    def test_blocks_github_commands_in_antigravity(self):
        self.check_antigravity_commands([
            "gh pr create", "/usr/bin/gh api user", "true && gh pr list",
        ], "deny")

    def test_blocks_unscoped_profiles(self):
        commands = [
            "s6-envdir ~/.config/s6-env/wandb gh api user",
            "s6-envdir /tmp/github-personal gh api user",
            "s6-envdir '~/.config/s6-env/github-agent' gh api user",
            "s6-envdir -I ~/.config/s6-env/github-agent gh api user",
            "s6-envdir -I ~/.config/s6-env/github-agent python3 branch_cleanup.py plan",
            's6-envdir "$unknown" gh api user',
        ]
        self.check_commands(commands, 2)
        self.check_antigravity_commands(commands, "deny")

    def test_allows_profiles_and_noncommands(self):
        commands = [
            "s6-envdir ~/.config/s6-env/github-agent gh pr view 123",
            "command s6-envdir /test-home/.config/s6-env/github-personal gh api user",
            "s6-envdir ~/.config/s6-env/github-agent python3 branch_cleanup.py plan",
            "echo gh", "rg gh README.md", "echo 'text; gh api user'",
            '# gh api user\necho ok', "cat <<'EOF'\ngh api user\nEOF",
            "echo '$(gh api user)'", "git status", "", "command -v gh",
        ]
        self.check_commands(commands, 0)
        self.check_antigravity_commands(commands, "allow")

    def test_documented_limits_are_advisory(self):
        self.check_commands([
            'tool=gh; "$tool" api user', "bash -c 'gh api user'",
            "env GH_PAGER=cat gh pr list", "if [", # invalid syntax
        ], 0)

    def test_antigravity_asks_on_unparseable_commands(self):
        self.check_antigravity_commands(["if ["], "ask")


if __name__ == "__main__":
    unittest.main()
