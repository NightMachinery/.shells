import json
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

import claude_code_usage
from claude_code_usage import TokenInfo, extract_cloud_credit, extract_windows, render_cloud_credit
from libs.common_sub_status import Style

NOW = 1700000000
NULL_DOLLARS = {"limit_dollars": None, "used_dollars": None, "remaining_dollars": None, "locked_reason": None}


def payload(**credit):
    entry = {"utilization": 0.8, "resets_at": NOW + 86400, "limit_dollars": 250,
             "used_dollars": 2, "remaining_dollars": 248, "locked_reason": None}
    entry.update(credit)
    return {"five_hour": dict(NULL_DOLLARS, utilization=0.0, resets_at=NOW + 3600),
            "iguana_necktie": entry}


class CloudCreditTest(unittest.TestCase):
    def test_found_by_name_and_normalized(self):
        credit = extract_cloud_credit(payload(), now=NOW)
        self.assertEqual((credit["key"], credit["remaining_dollars"], credit["limit_dollars"]),
                         ("iguana_necktie", 248.0, 250.0))
        self.assertEqual(credit["expires_at"], NOW + 86400)
        self.assertTrue(credit["available"])

    def test_found_by_shape_when_renamed(self):
        data = payload()
        data["new_name"] = data.pop("iguana_necktie")
        self.assertEqual(extract_cloud_credit(data, now=NOW)["key"], "new_name")

    def test_absent_when_dollars_are_null(self):
        self.assertIsNone(extract_cloud_credit(payload(**NULL_DOLLARS), now=NOW))
        self.assertIsNone(extract_cloud_credit({"five_hour": NULL_DOLLARS}, now=NOW))

    def test_spent_or_expired_is_hidden_unless_asked(self):
        style = Style(False)
        for credit in (extract_cloud_credit(payload(remaining_dollars=0, used_dollars=250), now=NOW),
                       extract_cloud_credit(payload(resets_at=NOW - 60), now=NOW)):
            self.assertFalse(credit["available"])
            self.assertIsNone(render_cloud_credit(style, credit))
            self.assertIn("Cloud credit: $", render_cloud_credit(style, credit, always=True))
        self.assertIsNone(render_cloud_credit(style, None, always=True))

    def test_credit_is_not_a_usage_window(self):
        keys = [window.key for window in extract_windows(payload())]
        self.assertEqual(keys, ["five_hour"])


class TokenSourceTest(unittest.TestCase):
    """Claude Code refreshes only the copy of its credential it uses, so the
    Keychain and .credentials.json can disagree; the live, later one wins."""

    def choose(self, keychain_in_s, files, own_dir=True):
        now = time.time()
        with tempfile.TemporaryDirectory() as tmp:
            shared = Path(tmp) / "shared" / ".credentials.json"
            config_dir = Path(tmp) / "work"
            for where, expires_in_s in files.items():
                path = shared if where == "shared" else config_dir / ".credentials.json"
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(json.dumps({"claudeAiOauth": {
                    "accessToken": f"file-{where}", "expiresAt": (now + expires_in_s) * 1000}}))
            keychain = [] if keychain_in_s is None else [TokenInfo(
                token="keychain", source="keychain:someone", expires_at_s=now + keychain_in_s)]
            with mock.patch.object(claude_code_usage, "CREDENTIALS_FILE", shared), \
                 mock.patch.object(claude_code_usage, "keychain_token_infos", return_value=(keychain, [])), \
                 mock.patch.object(claude_code_usage, "keychain_account_candidates", return_value=["someone"]):
                return claude_code_usage.get_token(
                    timeout=1, profile_label="token-source-test", allow_global_env=False,
                    config_dir=str(config_dir) if own_dir else None).token

    def test_stale_keychain_loses_to_live_file(self):
        self.assertEqual(self.choose(-3600, {"shared": 3600}, own_dir=False), "file-shared")

    def test_later_expiry_wins_between_live_tokens(self):
        self.assertEqual(self.choose(7200, {"shared": 3600}, own_dir=False), "keychain")
        self.assertEqual(self.choose(3600, {"shared": 7200}, own_dir=False), "file-shared")

    def test_live_keychain_beats_expired_file(self):
        self.assertEqual(self.choose(60, {"shared": -60}, own_dir=False), "keychain")

    def test_profile_with_own_dir_uses_its_own_file(self):
        self.assertEqual(self.choose(-3600, {"own": 3600, "shared": 7200}), "file-own")

    def test_profile_with_own_dir_never_takes_the_shared_file(self):
        #: The shared file is the default profile's: never mix accounts.
        self.assertEqual(self.choose(-3600, {"shared": 7200}), "keychain")
        with self.assertRaises(claude_code_usage.UsageError):
            self.choose(None, {"shared": 7200})


if __name__ == "__main__":
    unittest.main()
