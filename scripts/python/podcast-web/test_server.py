import http.client
import importlib.util
import json
import sqlite3
from pathlib import Path
import tempfile
import threading
import time
import unittest
from unittest.mock import patch
import xml.etree.ElementTree as ET
from download_support import YouTubeCookies
from podcast_dates import append_upload_date, format_upload_date

spec = importlib.util.spec_from_file_location("podcast_web", Path(__file__).with_name("server.py"))
web = importlib.util.module_from_spec(spec)
spec.loader.exec_module(web)
ID = "abcdefghijk"
CHANNEL = "UC" + "x" * 22


class CatalogTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.catalog = web.Catalog(self.root / "state", self.root / "audio", "https://example.com/audio", CHANNEL, "Test library")

    def tearDown(self):
        self.catalog.pool.shutdown(wait=True)
        self.temp.cleanup()

    def seed(self, vid=ID, title="An older episode"):
        with self.catalog.db() as db:
            db.execute("INSERT OR IGNORE INTO episodes(id,title) VALUES(?,?)", (vid, title))
            db.execute("INSERT OR IGNORE INTO membership VALUES('uploads',?,0)", (vid,))

    def test_downloaded_matching_and_archive_survive_refresh(self):
        self.seed(title="سلام: یک گفت‌وگو")
        path = self.catalog.audio / "سلام یک گفتوگو.m4a"
        path.write_bytes(b"audio fixture")
        snap = self.catalog.snapshot()
        remote = next(e for e in snap["episodes"] if e["id"] == ID)
        self.assertIn("%", remote["audio_url"])
        self.assertEqual(len(snap["episodes"]), 1, "Local and catalog rows must not duplicate the same audio")
        self.catalog.archive([ID], True)
        self.catalog.extract = lambda url: {"entries": [{"id": ID, "title": "Renamed title"}]}
        self.catalog.refresh("uploads")
        restarted = web.Catalog(self.catalog.state, self.catalog.audio, self.catalog.base_url, CHANNEL, "Test library")
        try:
            self.assertTrue(next(e for e in restarted.snapshot()["episodes"] if e["id"] == ID)["archived"])
            restarted.archive([ID], False)
            self.assertFalse(next(e for e in restarted.snapshot()["episodes"] if e["id"] == ID)["archived"])
        finally:
            restarted.pool.shutdown()
        self.assertTrue(path.exists())

    def test_existing_metadata_maps_renamed_audio_by_video_id(self):
        self.seed(title="New YouTube title")
        (self.catalog.audio / "Old title.m4a").write_bytes(b"fixture")

        class Media(dict):
            info = type("Info", (), {"length": 120})()

        media = Media(title=["Old title"], comment=[f"https://www.youtube.com/watch?v={ID}"], date=["2020-02-03"])
        with patch("mutagen.File", return_value=media):
            snap = self.catalog.snapshot()
        rows = [e for e in snap["episodes"] if e["audio_url"]]
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0]["id"], ID)
        self.assertEqual(rows[0]["published"], "20200203")

    def test_playlist_estimate_stays_separate_from_exact_upload_date(self):
        self.catalog.extract = lambda url: {"entries": [{"id": ID, "timestamp": 1632592800}]}
        self.catalog.refresh("uploads")
        row = self.catalog.snapshot()["episodes"][0]
        self.assertIsNone(row["published"])
        self.assertEqual(row["published_display"], "")
        self.assertEqual(row["published_estimate_display"], "Around 1400 Jalali / 2021 Gregorian")

        with patch.object(self.catalog, "extract", return_value={"upload_date": "20210925"}) as extract:
            exact = self.catalog.lookup_date(ID)
            self.assertEqual(exact["published"], "20210925")
            self.assertEqual(exact["published_display"], "1400/Mehr7/3 Saturday 25/September9/2021")
            self.assertFalse(extract.call_args.kwargs["extract_flat"])
            self.assertEqual(self.catalog.lookup_date(ID), exact)
            extract.assert_called_once()

        self.catalog.refresh("uploads")
        row = self.catalog.snapshot()["episodes"][0]
        self.assertEqual(row["published"], "20210925")
        self.assertNotIn("published_estimate_display", row)

    def test_complete_catalog_playlist_and_failed_refresh_preserves_cache(self):
        entries = [{"id": f"{i:011d}", "title": f"Episode {i}", "view_count": i} for i in range(123)]
        self.catalog.extract = lambda url: {"entries": entries}
        self.catalog.refresh("uploads")
        snapshot = self.catalog.snapshot()
        self.assertEqual(len(snapshot["memberships"]["uploads"]), 123)
        self.assertEqual(snapshot["episodes"][0]["view_count"], 0)
        self.catalog.extract = lambda url: {"entries": [{"id": "PLabcdefghijk", "title": "A playlist"}]}
        self.catalog.refresh("playlists")
        self.catalog.extract = lambda url: {"entries": [
            {"id": e["id"], "title": e["title"]} for e in entries[100:]
        ]}
        self.catalog.refresh("PLabcdefghijk")
        snapshot = self.catalog.snapshot()
        self.assertEqual(len(snapshot["memberships"]["PLabcdefghijk"]), 23)
        self.assertEqual(next(e["view_count"] for e in snapshot["episodes"] if e["id"] == entries[-1]["id"]), 122)
        self.catalog.extract = lambda url: (_ for _ in ()).throw(ValueError("offline"))
        with self.assertLogs(level="ERROR"):
            self.catalog.refresh("uploads")
        self.assertEqual(len(self.catalog.snapshot()["memberships"]["uploads"]), 123)
        self.assertEqual(self.catalog.refreshes["uploads"]["status"], "error")

    def test_shorts_index_preserves_lengths_and_does_not_guess_from_duration(self):
        regular, short = "regular0001", "short000001"
        self.catalog.extract = lambda url: {"entries": [
            {"id": regular, "title": "A short regular video", "duration": 45},
            {"id": short, "title": "A Short", "duration": 90}]}
        self.catalog.refresh("uploads")
        self.catalog.extract = lambda url: {"entries": [{"id": short, "title": "A Short"}]}
        self.catalog.refresh("shorts")
        # Uploads and playlist responses often use watch URLs even for Shorts.
        self.catalog.extract = lambda url: {"entries": [{"id": short, "title": "A Short", "url": "https://www.youtube.com/watch?v=" + short}]}
        self.catalog.refresh("uploads")
        rows = {e["id"]: e for e in self.catalog.snapshot()["episodes"]}
        self.assertFalse(rows[regular]["is_short"])
        self.assertTrue(rows[short]["is_short"])
        self.assertEqual(rows[short]["duration"], 90)

    def test_shorts_url_and_missing_tab(self):
        self.catalog.extract = lambda url: {"entries": [{"id": ID, "title": "Short", "url": "https://www.youtube.com/shorts/" + ID}]}
        self.catalog.refresh("uploads")
        self.assertTrue(self.catalog.snapshot()["episodes"][0]["is_short"])
        self.catalog.extract = lambda url: (_ for _ in ()).throw(ValueError("This channel does not have a shorts tab"))
        self.catalog.refresh("shorts")
        self.assertEqual(self.catalog.refreshes["shorts"]["status"], "ready")
        self.assertTrue(self.catalog.snapshot()["episodes"][0]["is_short"])

    def test_existing_catalog_gains_metadata_columns_without_losing_archives(self):
        state = self.root / "legacy"
        state.mkdir()
        with sqlite3.connect(state / "catalog.sqlite") as db:
            db.execute("CREATE TABLE episodes(id TEXT PRIMARY KEY,title TEXT NOT NULL,duration REAL,published TEXT,archived INTEGER DEFAULT 0)")
            db.execute("INSERT INTO episodes VALUES(?,?,?,NULL,1)", (ID, "Keep this", 180))
            db.execute("CREATE TABLE sources(id TEXT PRIMARY KEY, updated REAL)")
            db.execute("INSERT INTO sources VALUES('uploads', 100), ('playlists', 100)")
        db.close()
        migrated = web.Catalog(state, self.root / "legacy-audio", "https://example.com/legacy", CHANNEL, "Legacy")
        try:
            snapshot = migrated.snapshot()
            row = snapshot["episodes"][0]
            self.assertTrue(row["archived"])
            self.assertEqual(row["duration"], 180)
            self.assertFalse(row["is_short"])
            self.assertIsNone(row["view_count"])
            self.assertEqual(snapshot["sources"], {"playlists": 100})
        finally:
            migrated.pool.shutdown()

    def test_feed_update_preserves_old_guids_and_is_idempotent(self):
        feed = self.catalog.audio / "feed.rss"
        feed.write_text('<rss version="2.0"><channel><title>Keep me</title><item><title>Old</title><guid>stable-guid</guid><enclosure url="https://example.com/old.m4a"/></item></channel></rss>')
        audio = self.catalog.audio / f"New title [{ID}].m4a"
        audio.write_bytes(b"fixture")
        info = {"id": ID, "title": "New title", "description": "<b>Text</b>", "duration": 123, "upload_date": "20260304"}
        self.catalog.add_to_feed(info, audio)
        once = feed.read_bytes()
        self.catalog.add_to_feed(info, audio)
        self.assertEqual(feed.read_bytes(), once)
        tree = ET.parse(feed)
        self.assertEqual(tree.findtext("./channel/title"), "Keep me")
        self.assertEqual(tree.findtext("./channel/item/guid"), "stable-guid")
        self.assertEqual(len(tree.findall("./channel/item")), 2)
        self.assertEqual(tree.findall("./channel/item")[1].findtext("{http://www.itunes.com/dtds/podcast-1.0.dtd}duration"), "123")
        self.assertTrue(tree.findall("./channel/item")[1].findtext("description").endswith("1404/Esfand12/13 Wednesday 4/March3/2026"))

    def test_original_date_format_and_no_invented_dates(self):
        self.assertEqual(format_upload_date("20260304"), "1404/Esfand12/13 Wednesday 4/March3/2026")
        self.assertEqual(format_upload_date("2024-03-20"), "1403/Farvardin1/1 Wednesday 20/March3/2024")
        once = append_upload_date("Description", "20260304")
        self.assertEqual(append_upload_date(once, "20260304"), once)
        self.assertEqual(append_upload_date("Description", None), "Description")
        self.assertEqual(append_upload_date("Description", "2024"), "Description")
        self.assertEqual(append_upload_date("Description", "20260230"), "Description")

    def test_catalog_exposes_the_shared_gregorian_jalali_date(self):
        with self.catalog.db() as db:
            self.catalog.upsert_episode(db,{'id':ID,'title':'Dated episode','upload_date':'20240921'})
        row=self.catalog.snapshot()['episodes'][0]
        self.assertEqual(row['published'],'20240921')
        self.assertEqual(row['published_display'],'1403/Shahrivar6/31 Saturday 21/September9/2024')

    def test_cli_metadata_and_feed_use_original_date_not_fake_date(self):
        import importlib.util
        import sys
        parent = Path(__file__).resolve().parents[1]
        sys.path.insert(0, str(parent))
        cli_spec = importlib.util.spec_from_file_location("podcaster_cli", parent / "podcaster.py")
        cli = importlib.util.module_from_spec(cli_spec)
        cli_spec.loader.exec_module(cli)
        episode = {"url": "https://example.com/test.m4a", "title": "Test", "description": "Original", "upload_date": "20260304", "date": 1, "file_path": "test.m4a", "size": 10, "duration": 20}
        feed = self.root / "cli.rss"
        cli.generate_rss_feed([dict(episode), dict(episode, url="https://example.com/second.m4a")], title="Test", description="Test", author="Test", album_art_url=None, output_path=str(feed), link_url="https://example.com", fake_dates=True)
        for item in ET.parse(feed).findall("./channel/item"):
            self.assertTrue(item.findtext("description").endswith("1404/Esfand12/13 Wednesday 4/March3/2026"))
            self.assertNotEqual(item.findtext("pubDate"), "Wed, 04 Mar 2026 00:00:00 GMT")

    def test_backfill_changes_only_descriptions_and_is_idempotent(self):
        import backfill_descriptions
        audio = self.catalog.audio / "original.m4a"
        audio.write_bytes(b"fixture")
        feed = self.catalog.audio / "feed.rss"
        feed.write_text('<rss><channel><item><title>Original</title><description>Keep this text</description><guid>stable-id</guid><pubDate>Mon, 01 Jan 2024 00:00:00 GMT</pubDate><enclosure url="https://example.com/original.m4a" length="7" type="audio/mp4"/></item></channel></rss>')
        with patch.object(backfill_descriptions, "File", return_value={"date": ["20260304"]}):
            preview = backfill_descriptions.backfill(self.catalog.audio)
            self.assertEqual(preview["updated"], 1)
            self.assertNotIn("Original upload date", feed.read_text())
            result = backfill_descriptions.backfill(self.catalog.audio, apply=True)
            self.assertEqual(result["updated"], 1)
            once = feed.read_bytes()
            self.assertEqual(backfill_descriptions.backfill(self.catalog.audio, apply=True)["unchanged"], 1)
            self.assertEqual(feed.read_bytes(), once)
        item = ET.parse(feed).find("./channel/item")
        self.assertEqual(item.findtext("guid"), "stable-id")
        self.assertEqual(item.findtext("pubDate"), "Mon, 01 Jan 2024 00:00:00 GMT")
        self.assertEqual(item.find("enclosure").get("length"), "7")
        self.assertTrue(item.findtext("description").startswith("Keep this text\n\nOriginal upload date:"))
        self.assertTrue(feed.with_name("feed.before-upload-dates.rss").exists())

    def test_channel_without_playlist_tab_and_manual_playlist(self):
        def extract(url):
            if url.endswith("/podcasts"):
                return {"entries": [{"id": "PLpodcastabcde", "title": "Podcast collection"}]}
            raise ValueError("This channel does not have a playlists tab")
        self.catalog.extract = extract
        self.catalog.refresh("playlists")
        self.assertEqual(self.catalog.refreshes["playlists"]["status"], "ready")
        self.assertEqual(self.catalog.snapshot()["playlists"][0]["title"], "Podcast collection")
        with patch.object(self.catalog, "schedule_refresh") as refresh:
            pid = self.catalog.add_playlist("https://www.youtube.com/playlist?list=PLabcdefghijk")
            refresh.assert_called_once_with("PLabcdefghijk")
            self.assertEqual(pid, "PLabcdefghijk")
        with self.assertRaises(ValueError):
            self.catalog.add_playlist("https://attacker.example/playlist?list=PLabcdefghijk")

    def test_backfill_reads_legacy_unescaped_filename(self):
        import backfill_descriptions
        audio = self.catalog.audio / "shorts #5870.m4a"
        audio.write_bytes(b"fixture")
        feed = self.catalog.audio / "feed.rss"
        feed.write_text('<rss><channel><item><description>Original</description><guid>stable</guid><enclosure url="https://example.com/shorts #5870.m4a"/></item></channel></rss>')
        with patch.object(backfill_descriptions, "File", return_value={"date": ["20260304"]}) as read:
            self.assertEqual(backfill_descriptions.backfill(self.catalog.audio, apply=True)["updated"], 1)
            self.assertEqual(read.call_args.args[0], audio)
        item = ET.parse(feed).find("./channel/item")
        self.assertEqual(item.find("enclosure").get("url"), "https://example.com/shorts #5870.m4a")
        self.assertEqual(item.findtext("guid"), "stable")

    def test_queue_deduplicates_and_respects_cli_lock(self):
        self.seed()
        started, release = threading.Event(), threading.Event()
        original = self.catalog.download_locked
        def download(vid):
            started.set()
            release.wait(3)
            self.catalog.job(vid, "done")
        self.catalog.download_locked = download
        lock = (self.catalog.audio.parent / ".podcaster.lock").open("a")
        web.fcntl.flock(lock, web.fcntl.LOCK_EX)
        try:
            self.catalog.enqueue(ID)
            self.catalog.enqueue(ID)
            self.assertFalse(started.wait(.15), "Worker must wait for the CLI's feed lock")
            self.assertEqual(len(self.catalog.busy), 1)
            web.fcntl.flock(lock, web.fcntl.LOCK_UN)
            self.assertTrue(started.wait(2))
        finally:
            release.set()
            lock.close()
            self.catalog.pool.shutdown(wait=True)
            self.catalog.download_locked = original

    def test_mock_download_updates_audio_feed_and_shared_archive(self):
        self.seed()
        audio = self.catalog.audio / f"An older episode [{ID}].m4a"
        class YDL:
            def __init__(self, options): self.options = options
            def __enter__(self): return self
            def __exit__(self, *args): pass
            def extract_info(self, url, download):
                audio.write_bytes(b"fixture")
                return {"id": ID, "title": "An older episode", "duration": 45}
            def prepare_filename(self, info): return str(audio.with_suffix(".webm"))
        with patch("yt_dlp.YoutubeDL", YDL):
            self.catalog.download(ID)
        row = next(e for e in self.catalog.snapshot()["episodes"] if e["id"] == ID)
        self.assertTrue(row["audio_url"].endswith(".m4a"))
        self.assertEqual(row["job"]["status"], "done")
        self.assertIn(f"youtube {ID}", (self.catalog.audio.parent / ".downloaded.txt").read_text())
        self.assertEqual(len(ET.parse(self.catalog.audio / "feed.rss").findall("./channel/item")), 1)

    def test_youtube_sign_in_retry_keeps_cookies_and_signed_urls_out_of_log(self):
        self.seed()
        cookies = self.catalog.youtube_cookies = YouTubeCookies(self.catalog.state)
        cookies.import_file("# Netscape HTTP Cookie File\n.youtube.com\tTRUE\t/\tTRUE\t0\tTEST\tfixture\n")
        original = cookies.path.read_bytes()
        audio = self.catalog.audio / f"An older episode [{ID}].m4a"
        attempts = []

        class YDL:
            def __init__(self, options): self.options = options
            def __enter__(self): return self
            def __exit__(self, *args): pass
            def extract_info(self, url, download):
                stream = self.options.get("cookiefile")
                attempts.append(bool(stream))
                logger = self.options["logger"]
                if not stream:
                    raise ValueError("Sign in to confirm you’re not a bot")
                assert "fixture" in stream.read()
                stream.write("modified by downloader")
                logger.warning("Media https://example.invalid/path?signature=private-signature\nCookie: TEST=fixture")
                audio.write_bytes(b"fixture")
                return {"id": ID, "title": "An older episode"}
            def prepare_filename(self, info): return str(audio)

        with patch("yt_dlp.YoutubeDL", YDL):
            self.catalog.download(ID)
        self.assertEqual(attempts, [False, True])
        self.assertEqual(cookies.path.read_bytes(), original)
        log = self.catalog.download_log(ID)
        self.assertEqual(log["status"], "done")
        messages = "\n".join(entry["message"] for entry in log["entries"])
        self.assertIn("Retrying with imported YouTube cookies", messages)
        self.assertIn("Media [URL] [redacted header]", messages)
        self.assertNotIn("private-signature", messages)
        self.assertNotIn("fixture", messages)

    def test_media_403_does_not_send_cookies(self):
        self.seed()
        cookies = self.catalog.youtube_cookies = YouTubeCookies(self.catalog.state)
        with patch.object(cookies, "stream") as stream, patch("yt_dlp.YoutubeDL") as ydl:
            ydl.return_value.__enter__.return_value.extract_info.side_effect = ValueError("HTTP Error 403: Forbidden")
            with self.assertLogs(level="ERROR"):
                self.catalog.download(ID)
            stream.assert_not_called()
            self.assertEqual(ydl.call_count, 1)
        self.assertEqual(self.catalog.download_log(ID)["entries"][-1]["message"], "HTTP Error 403: Forbidden")

    def test_cookie_import_filters_other_domains_and_preserves_valid_export(self):
        cookies = YouTubeCookies(self.catalog.state)
        cookies.import_file("# Netscape HTTP Cookie File\n"
                            ".example.net\tTRUE\t/\tTRUE\t0\tFOREIGN\toutside\n"
                            "#HttpOnly_.youtube.com\tTRUE\t/\tTRUE\t0\tTEST\tyoutube\n")
        content = cookies.path.read_text()
        self.assertIn("#HttpOnly_.youtube.com", content)
        self.assertNotIn("outside", content)
        self.assertEqual(cookies.path.stat().st_mode & 0o777, 0o600)
        with self.assertRaisesRegex(ValueError, "invalid YouTube row"):
            cookies.import_file("# Netscape HTTP Cookie File\n.youtube.com\tTRUE\t/\tTRUE\tsecret\tNAME\tvalue\n")
        self.assertEqual(cookies.path.read_text(), content)
        cookies.remove()
        self.assertFalse(cookies.status()["configured"])
        self.assertIsNone(cookies.stream())

    def test_http_rejects_cross_origin_and_invalid_payloads(self):
        self.seed()
        server = web.ThreadingHTTPServer(("127.0.0.1", 0), web.Handler)
        server.catalog = self.catalog
        worker = threading.Thread(target=server.serve_forever, daemon=True)
        worker.start()
        host = f"127.0.0.1:{server.server_port}"
        def post(path, body, extra):
            connection = http.client.HTTPConnection("127.0.0.1", server.server_port)
            connection.request("POST", path, json.dumps(body), headers={"Content-Type": "application/json", **extra})
            response = connection.getresponse()
            result = response.status
            response.read()
            connection.close()
            return result
        try:
            self.assertEqual(post("/archive", {"ids": [ID], "archived": True}, {}), 403)
            self.assertEqual(post("/archive", {"ids": [ID], "archived": True}, {"X-Podcast-Action": "1", "Origin": "https://attacker.example"}), 403)
            headers = {"X-Podcast-Action": "1", "Origin": f"http://{host}"}
            self.assertEqual(post("/archive", {"ids": [ID], "archived": True}, headers), 202)
            self.assertEqual(post("/archive", {"ids": [ID], "archived": "false"}, headers), 400)
            self.assertEqual(post("/download", {"id": "$(printf sentinel)"}, headers), 400)
            self.assertEqual(post("/refresh", {"source": []}, headers), 400)
        finally:
            server.shutdown()
            server.server_close()
            worker.join()


if __name__ == "__main__":
    unittest.main()
