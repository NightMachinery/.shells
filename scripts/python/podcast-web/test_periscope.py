import json
from pathlib import Path
import tempfile
import threading
import unittest
import xml.etree.ElementTree as ET
from unittest.mock import patch, Mock
from urllib.request import urlopen, Request
from urllib.error import HTTPError

from library import Library
from periscope_source import PeriscopeError, episode, save_audio
from server import Catalog, Handler, ThreadingHTTPServer


def post(identifier):
    return {"id": identifier, "has_audio": True, "locked": False, "title": f"Episode {identifier}",
            "published_at": "2026-12-20T21:00:00Z", "audio_duration": 503, "access": "premium"}


class PeriscopeTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        primary = Catalog(root / "state", root / "public" / "first", "https://example.org/first",
                          "UC" + "a" * 22, "First")
        self.addCleanup(primary.pool.shutdown)
        self.library = Library(primary, Catalog, policy_file=root / "policy.json",
                               public_app_path="/podcasts/", settings_path=root / "settings/library.toml")
        self.addCleanup(self.library.refresh_pool.shutdown)
        self.addCleanup(self.library.playlist_pool.shutdown)
        (primary.state / "secrets").mkdir()
        (primary.state / "secrets/periscope.json").write_text("{}")
        with patch.object(self.library, "schedule_catalog"):
            self.library.add("app.periscopepod.com")
        self.catalog = self.library.catalog("periscope")

    def test_expired_session_renews_and_keeps_device_private(self):
        client = self.catalog.client
        account = {"email": "subscriber@example.org", "password": "fixture", "device": "player"}
        client.path.write_text(json.dumps(account))

        def get(url, **kwargs):
            if url.endswith("/api/user"):
                return Mock(status_code=401)
            client.session.cookies.set("XSRF-TOKEN", "csrf%3D")
            return Mock(status_code=204)

        response = Mock(status_code=200)
        response.json.return_value = {"data": {"email": account["email"]}}
        with patch.object(client.session, "get", side_effect=get), patch.object(
                client.session, "post", return_value=response) as login:
            self.assertEqual(client.authenticate(), "player")
        self.assertEqual(login.call_args.kwargs["headers"]["X-XSRF-TOKEN"], "csrf=")
        self.assertEqual(client.path.stat().st_mode & 0o777, 0o600)
        self.assertNotIn(account["email"], json.dumps(self.library.snapshot("periscope")))
        self.assertNotIn("password", json.dumps(self.library.export_settings()))

    def test_paginated_audio_refresh_and_failed_refresh_preserves_cache(self):
        client = self.catalog.client
        pages = [Mock(), Mock()]
        pages[0].json.return_value = {"data": [post(2), dict(post(3), has_audio=False)],
                                      "meta": {"current_page": 1, "last_page": 2}}
        pages[1].json.return_value = {"data": [post(2), post(1)],
                                      "meta": {"current_page": 2, "last_page": 2}}
        with patch.object(client, "authenticate"), patch.object(client, "get", side_effect=pages):
            self.catalog.refresh("uploads")
        self.catalog.archive(["ps_2"], True)
        with patch.object(client, "entries", side_effect=RuntimeError("private-url")):
            self.catalog.refresh("uploads")
        snap = self.library.snapshot("periscope")
        self.assertEqual(snap["memberships"]["uploads"], ["ps_2", "ps_1"])
        self.assertEqual(snap["refreshes"]["uploads"]["status"], "error")
        self.assertNotIn("private-url", json.dumps(snap))
        item = next(e for e in snap["episodes"] if e["id"] == "ps_2")
        self.assertTrue(item["archived"])
        self.assertEqual(item["published"], "20261221")
        self.assertEqual(item["source_url"], "https://app.periscopepod.com/#/posts/2")
        self.assertEqual(item["duration"], 503)
        self.assertIsNone(episode(dict(post(4), locked=True)))

    def test_private_feed_and_seekable_audio(self):
        def download(identifier, target):
            target.write_bytes(b"0123456789")
            return episode(post(1))

        with patch.object(self.catalog.client, "download", side_effect=download):
            self.catalog.download_locked("ps_1")
        self.library.rebuild_feeds()
        self.assertFalse(self.catalog.audio.is_relative_to(self.library.audio_root))
        self.assertNotIn("ps_1", (self.library.audio_root / "feeds/global.rss").read_text())
        with self.assertRaises(ValueError):
            self.library.create_mix(["periscope"])
        with self.assertRaises(ValueError):
            self.library.set_excluded("periscope", False)
        with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as server:
            server.library = self.library
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            base = f"http://127.0.0.1:{server.server_port}/periscope/"
            try:
                with urlopen(base + "feed.rss") as feed:
                    self.assertIn(b"/podcasts/api/periscope/Audio%20%5Bps_1%5D.mp3", feed.read())
                url = base + "Audio%20%5Bps_1%5D.mp3"
                with urlopen(Request(url, headers={"Range": "bytes=3-5"})) as response:
                    self.assertEqual(response.status, 206)
                    self.assertEqual(response.read(), b"345")
                for path in ["..%2Fcatalog.sqlite", "Audio%20%5Bps_1%5D.mp3.part"]:
                    with self.assertRaises(HTTPError) as error:
                        urlopen(base + path)
                    error.exception.close()
                    self.assertEqual(error.exception.code, 404)
            finally:
                server.shutdown()
                thread.join()

    def test_reader_links_are_file_specific_and_revocable(self):
        def download(identifier, target):
            target.write_bytes(b"0123456789")
            return episode(post(1))

        cat = self.catalog
        with patch.object(cat.client, "download", side_effect=download):
            cat.download_locked("ps_1")
        self.assertNotIn("private_reader", cat.snapshot())
        cat.reader_key.write_bytes(b"x" * 32)
        feed_url = cat.snapshot()["feed_url"]
        self.assertTrue(feed_url.startswith("https://example.org/podcast-reader/"))
        feed_token = feed_url.split("/")[-2]
        with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as server:
            server.library = self.library
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            base = f"http://127.0.0.1:{server.server_port}/reader/"

            def read(name, token, method="GET", **headers):
                headers["X-Podcast-Token"] = token
                return urlopen(Request(base + name, headers=headers, method=method))

            try:
                with read("feed.rss", feed_token) as response:
                    body = response.read()
                self.assertNotIn(feed_token.encode(), body)
                self.assertNotIn(b"/api/periscope/", body)
                with read("feed.rss", feed_token, method="HEAD") as response:
                    self.assertEqual(int(response.headers["Content-Length"]), len(body))
                    self.assertFalse(response.read())
                enclosure = ET.fromstring(body).find("channel/item/enclosure")
                token, name = enclosure.get("url").split("/")[-2:]
                self.assertEqual(name, "1.mp3")
                with read(name, token, Range="bytes=4-6") as response:
                    self.assertEqual(response.status, 206)
                    self.assertEqual(response.read(), b"456")
                for path, invalid in [(name, feed_token), ("feed.rss", token), ("feed.rss", "")]:
                    with self.assertRaises(HTTPError) as error:
                        read(path, invalid)
                    error.exception.close()
                    self.assertEqual(error.exception.code, 404)
                cat.reader_key.write_bytes(b"y" * 32)
                with self.assertRaises(HTTPError) as error:
                    read("feed.rss", feed_token)
                error.exception.close()
                self.assertNotEqual(cat.snapshot()["feed_url"], feed_url)
            finally:
                server.shutdown()
                thread.join()

    def test_download_errors_are_redacted_and_partial_file_removed(self):
        with patch.object(self.catalog.client, "download", side_effect=RuntimeError("private-url")):
            self.catalog.download_locked("ps_1")
        self.assertNotIn("private-url", json.dumps(self.catalog.download_log("ps_1")))
        self.assertFalse(list(self.catalog.audio.glob("*.part")))
        with self.assertRaises(PeriscopeError):
            save_audio("https://example.com/audio", self.catalog.audio / "bad.mp3")
