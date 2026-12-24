#!/usr/bin/env python3
"""Private podcast catalog. Deployment-specific values come from the environment."""
import argparse
import concurrent.futures
import fcntl
import email.utils
import hashlib
import json
import logging
import mimetypes
import os
from pathlib import Path
import re
import sqlite3
import threading
import time
import unicodedata
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import quote, unquote, urlsplit, parse_qs
import xml.etree.ElementTree as ET
from podcast_dates import append_upload_date, format_estimated_year, format_upload_date, parse_upload_date
from download_support import DownloadLogger, safe_log, youtube_needs_login
from presentation import cover_url, episode_title, image_bytes, mark_feed_updated, set_cover, set_duration

VIDEO = re.compile(r"^[A-Za-z0-9_-]{11}$")
EPISODE = re.compile(r"(?:[A-Za-z0-9_-]{11}|(?:tg|ps)_[1-9][0-9]{0,18})\Z")
PLAYLIST = re.compile(r"^[A-Za-z0-9_-]{10,100}$")


def normalized(title):
    title = episode_title(title, "youtube")
    return "".join(c for c in unicodedata.normalize("NFKC", title).replace("ي", "ی").replace("ك", "ک").casefold() if c.isalnum())


class Catalog:
    source_type = "youtube"
    date_lookup_slot = threading.Lock()

    @property
    def artwork_url(self):
        return cover_url(self.audio, self.base_url)

    @property
    def rss_artwork_url(self):
        return cover_url(self.audio, self.base_url, rss=True)

    def channel_picture(self):
        from yt_dlp import YoutubeDL

        with YoutubeDL({"extract_flat": "in_playlist", "skip_download": True, "quiet": True,
                        "playlistend": 1, "socket_timeout": 15, "retries": 1}) as ydl:
            info = ydl.extract_info(self.channel_url + "/videos", download=False)
        avatar = next((t["url"] for t in info.get("thumbnails", []) if t.get("id") == "avatar_uncropped"), None)
        return image_bytes(avatar, host_suffix="googleusercontent.com") if avatar else None

    @property
    def channel_url(self):
        return "https://www.youtube.com/channel/" + self.channel

    def episode_url(self, identifier):
        return "https://www.youtube.com/watch?v=" + identifier

    def __init__(self, state, audio, base_url, channel, title, *, pool=None, on_download=None):
        self.state, self.audio = Path(state), Path(audio)
        self.state.mkdir(parents=True, exist_ok=True)
        self.audio.mkdir(parents=True, exist_ok=True)
        self.base_url, self.channel, self.title = base_url.rstrip("/"), channel, title
        self.pool = pool or concurrent.futures.ThreadPoolExecutor(max_workers=1)
        self.on_download = on_download
        self.on_playlists = None
        self.on_archive = None
        self.on_playlist_added = None
        self.youtube_cookies = None
        self.lock = threading.RLock()
        self.busy = set()
        self.refreshes = {}
        self.last_scan = 0
        self.audio_by_id, self.audio_by_title, self.audio_dates = {}, {}, {}
        self.file_cache = {}
        with self.db() as db:
            db.executescript("""
            PRAGMA journal_mode=WAL;
            CREATE TABLE IF NOT EXISTS episodes(id TEXT PRIMARY KEY, title TEXT NOT NULL, duration REAL, published TEXT, archived INTEGER DEFAULT 0);
            CREATE TABLE IF NOT EXISTS playlists(id TEXT PRIMARY KEY, title TEXT NOT NULL);
            CREATE TABLE IF NOT EXISTS membership(playlist TEXT, video TEXT, position INTEGER, PRIMARY KEY(playlist,video));
            CREATE TABLE IF NOT EXISTS sources(id TEXT PRIMARY KEY, updated REAL);
            CREATE TABLE IF NOT EXISTS jobs(id TEXT PRIMARY KEY, status TEXT, error TEXT, updated REAL);
            CREATE TABLE IF NOT EXISTS download_logs(
              seq INTEGER PRIMARY KEY, id TEXT NOT NULL, at REAL NOT NULL, level TEXT NOT NULL, message TEXT NOT NULL
            );
            CREATE INDEX IF NOT EXISTS download_logs_episode ON download_logs(id,seq);
            UPDATE jobs SET status='error', error='Interrupted by restart; retry the download.' WHERE status IN ('queued','downloading');
            """)
            db.execute("BEGIN IMMEDIATE")
            columns = {row[1] for row in db.execute("PRAGMA table_info(episodes)")}
            if "is_short" not in columns:
                db.execute("ALTER TABLE episodes ADD COLUMN is_short INTEGER NOT NULL DEFAULT 0")
            if "view_count" not in columns:
                # Backfill counts on the next catalog refresh while keeping all cached episodes.
                db.execute("ALTER TABLE episodes ADD COLUMN view_count INTEGER")
                db.execute("DELETE FROM sources WHERE id='uploads'")
            if "published_estimate" not in columns:
                db.execute("ALTER TABLE episodes ADD COLUMN published_estimate TEXT")
                if self.source_type == "youtube":
                    db.execute("DELETE FROM sources WHERE id='uploads'")

    def db(self):
        db = sqlite3.connect(self.state / "catalog.sqlite", timeout=30)
        db.row_factory = sqlite3.Row
        return Transaction(db)

    def extract(self, url, **options):
        from yt_dlp import YoutubeDL
        defaults = {"extract_flat": "in_playlist", "skip_download": True, "quiet": True,
                    "ignoreerrors": False, "socket_timeout": 30, "retries": 2,
                    "extractor_args": {"youtubetab": {"approximate_date": ["true"]}}}
        with YoutubeDL({**defaults, **options}) as ydl:
            return ydl.extract_info(url, download=False)

    def schedule_refresh(self, source="uploads", *, executor=None):
        if not isinstance(source, str):
            raise ValueError("Expected a source name")
        if source not in ("uploads", "playlists", "shorts"):
            with self.db() as db:
                if not db.execute("SELECT 1 FROM playlists WHERE id=?", (source,)).fetchone():
                    raise ValueError("Unknown playlist")
        with self.lock:
            if self.refreshes.get(source, {}).get("status") == "loading":
                return
            self.refreshes[source] = {"status": "loading", "error": None}
            # Catalog fetches do not wait behind audio downloads.
            if executor is None:
                threading.Thread(target=self.refresh, args=(source,), daemon=True).start()
            else:
                executor.submit(self.refresh, source)

    def refresh(self, source):
        try:
            if source == "playlists":
                # YouTube can expose podcast collections only on the Podcasts
                # tab, even when the channel has no Playlists tab at all.
                entries = []
                for tab in ("podcasts", "playlists"):
                    try:
                        result = self.extract(f"https://www.youtube.com/channel/{self.channel}/{tab}")
                        entries.extend(e for e in result.get("entries", []) if e)
                    except Exception as exc:
                        if "does not have a" in str(exc) and " tab" in str(exc):
                            continue
                        raise
                info = {"entries": entries}
            elif source == "shorts":
                try:
                    info = self.extract(f"https://www.youtube.com/channel/{self.channel}/shorts")
                except Exception as exc:
                    if "does not have a" not in str(exc) or " tab" not in str(exc):
                        raise
                    info = {"entries": []}
            else:
                url = f"https://www.youtube.com/playlist?list={'UU' + self.channel[2:] if source == 'uploads' else source}"
                info = self.extract(url)
            if not info or "entries" not in info:
                raise ValueError("YouTube returned no catalog; try refresh again.")
            entries = [e for e in info["entries"] if e]
            with self.db() as db:
                if source == "playlists":
                    for e in entries:
                        pid = e.get("id", "")
                        if PLAYLIST.fullmatch(pid):
                            db.execute("INSERT INTO playlists VALUES(?,?) ON CONFLICT(id) DO UPDATE SET title=excluded.title", (pid, e.get("title") or pid))
                else:
                    if source != "uploads" and info.get("title"):
                        db.execute("UPDATE playlists SET title=? WHERE id=?", (info["title"], source))
                    # Replace membership only after a successful complete fetch.
                    db.execute("DELETE FROM membership WHERE playlist=?", (source,))
                    for pos, e in enumerate(entries):
                        vid = e.get("id", "")
                        if not VIDEO.fullmatch(vid):
                            continue
                        self.upsert_episode(db, e, source == "shorts")
                        db.execute("INSERT OR IGNORE INTO membership VALUES(?,?,?)", (source, vid, pos))
                db.execute("INSERT INTO sources VALUES(?,?) ON CONFLICT(id) DO UPDATE SET updated=excluded.updated", (source, time.time()))
            with self.lock:
                self.refreshes[source] = {"status": "ready", "error": None}
            if source == "playlists" and self.on_playlists:
                self.on_playlists(self)
        except Exception as exc:
            logging.exception("Catalog refresh failed")
            with self.lock:
                self.refreshes[source] = {"status": "error", "error": str(exc)[-600:]}

    @staticmethod
    def upsert_episode(db, entry, is_short=False):
        is_short = is_short or entry.get("is_short") is True or any(
            "/shorts/" in (entry.get(key) or "") for key in ("url", "webpage_url"))
        stamp = entry.get("timestamp")
        estimate = None
        if stamp and not entry.get("upload_date") and entry.get("live_status") not in ("is_live", "is_upcoming"):
            estimate = time.strftime("%Y%m%d", time.gmtime(stamp))
        db.execute("""INSERT INTO episodes(id,title,duration,published,is_short,view_count,published_estimate) VALUES(?,?,?,?,?,?,?)
            ON CONFLICT(id) DO UPDATE SET title=excluded.title,
            duration=coalesce(excluded.duration,episodes.duration),
            published=coalesce(excluded.published,episodes.published),
            is_short=max(episodes.is_short,excluded.is_short),
            view_count=coalesce(excluded.view_count,episodes.view_count),
            published_estimate=coalesce(episodes.published_estimate,excluded.published_estimate)""",
            (entry["id"], entry.get("title") or entry["id"], entry.get("duration"),
             entry.get("upload_date"), bool(is_short), entry.get("view_count"), estimate))

    def lookup_date(self, vid):
        from yt_dlp.utils import DownloadError

        if self.source_type != "youtube" or not isinstance(vid, str) or not VIDEO.fullmatch(vid):
            raise ValueError("Choose a YouTube episode to check its upload date.")
        with self.db() as db:
            row = db.execute("SELECT published FROM episodes WHERE id=?", (vid,)).fetchone()
        if row is None:
            raise ValueError("Unknown episode.")
        date = parse_upload_date(row["published"])
        if date is None:
            if not self.date_lookup_slot.acquire(blocking=False):
                raise ValueError("Another date lookup is in progress. Try again shortly.")
            try:
                info = self.extract(self.episode_url(vid), extract_flat=False, noplaylist=True,
                                    ignore_no_formats_error=True, socket_timeout=12, retries=0, extractor_retries=0)
                date = parse_upload_date((info or {}).get("upload_date"))
                if date is None:
                    raise ValueError("YouTube did not provide an exact upload date.")
                with self.db() as db:
                    db.execute("UPDATE episodes SET published=? WHERE id=?", (date.strftime("%Y%m%d"), vid))
            except DownloadError as error:
                raise ValueError("YouTube could not provide the upload date. Try again later.") from error
            finally:
                self.date_lookup_slot.release()
        published = date.strftime("%Y%m%d")
        return {"published": published, "published_display": format_upload_date(published)}

    def scan_audio(self, force=False):
        with self.lock:
            if not force and time.monotonic() - self.last_scan < 15:
                return
            by_id, by_title, audio_dates, records = {}, {}, {}, []
            for p in sorted(self.audio.iterdir()):
                if p.suffix.lower() not in (".m4a", ".mp3", ".m4b", ".ogg", ".opus", ".wav") or not p.is_file() or not p.stat().st_size:
                    continue
                url = self.base_url + "/" + quote(p.name, safe="")
                match = re.search(r"\[([A-Za-z0-9_-]+)\]$", p.stem)
                if match and not EPISODE.fullmatch(match[1]):
                    match = None
                if match:
                    by_id[match[1]] = url
                by_title[normalized(p.stem)] = url
                if match:
                    by_title[normalized(p.stem[:match.start()].strip())] = url
                fingerprint = (p.stat().st_size, p.stat().st_mtime_ns)
                cached = self.file_cache.get(p.name)
                if not cached or cached[0] != fingerprint:
                    metadata = {}
                    try:
                        from mutagen import File
                        media = File(p, easy=True)
                        if media:
                            date = parse_upload_date(media.get("date", [None])[0])
                            metadata = {"title": media.get("title", [p.stem])[0],
                                        "duration": int(media.info.length),
                                        "published": date.strftime("%Y%m%d") if date else None}
                            comments = " ".join(media.get("comment", []) + media.get("purl", []))
                            source = re.search(r"(?:youtu\.be/|[?&]v=)([A-Za-z0-9_-]{11})", comments)
                            if source:
                                metadata["id"] = source[1]
                    except Exception:
                        logging.debug("Could not read audio tags for %s", p.name, exc_info=True)
                    self.file_cache[p.name] = (fingerprint, metadata)
                metadata = self.file_cache[p.name][1]
                vid = match[1] if match else metadata.get("id")
                if vid:
                    by_id[vid] = url
                by_title[normalized(metadata.get("title", p.stem))] = url
                if metadata.get("published"):
                    audio_dates[url] = metadata["published"]
                records.append((vid or hashlib.sha256(url.encode()).hexdigest()[:11],
                                metadata.get("title", p.stem), metadata.get("duration"), metadata.get("published")))
            # Existing filenames were sanitized by yt-dlp; RSS retains their real titles.
            feed = self.audio / "feed.rss"
            if feed.exists():
                try:
                    for item in ET.parse(feed).findall("./channel/item"):
                        enclosure = item.find("enclosure")
                        if enclosure is None:
                            continue
                        filename = Path(unquote(urlsplit(enclosure.get("url", "")).path)).name
                        p = self.audio / filename
                        if p.is_file() and p.stat().st_size:
                            by_title[normalized(item.findtext("title", ""))] = self.base_url + "/" + quote(filename, safe="")
                except ET.ParseError:
                    logging.warning("Feed is being rewritten; using filenames until next scan")
            self.audio_by_id, self.audio_by_title, self.audio_dates = by_id, by_title, audio_dates
            with self.db() as db:
                db.executemany("INSERT OR IGNORE INTO episodes(id,title,duration,published) VALUES(?,?,?,?)", records)
            self.last_scan = time.monotonic()

    def snapshot(self):
        self.scan_audio()
        with self.db() as db:
            episodes = [dict(e) for e in db.execute("SELECT * FROM episodes")]
            memberships = {}
            for m in db.execute("SELECT playlist,video FROM membership ORDER BY position"):
                memberships.setdefault(m["playlist"], []).append(m["video"])
            playlists = [dict(p) for p in db.execute("SELECT * FROM playlists ORDER BY title")]
            jobs = {j["id"]: dict(j) for j in db.execute("SELECT * FROM jobs")}
            for job in jobs.values():
                if job["error"]:
                    job["error"] = safe_log(job["error"])
            sources = {r["id"]: r["updated"] for r in db.execute("SELECT * FROM sources")}
        for e in episodes:
            e["audio_url"] = self.audio_by_id.get(e["id"]) or self.audio_by_title.get(normalized(e["title"]))
            e["published_display"] = format_upload_date(e["published"])
            if not e["published_display"] and e["audio_url"] in self.audio_dates:
                e["published"] = self.audio_dates[e["audio_url"]]
                e["published_display"] = format_upload_date(e["published"])
            estimate = e.pop("published_estimate")
            if not e["published_display"] and estimate:
                e["published_estimate_display"] = format_estimated_year(estimate)
            e["archived"] = bool(e["archived"])
            e["job"] = jobs.get(e["id"])
            e["source_url"] = self.episode_url(e["id"])
            e["source_label"] = {"telegram": "Telegram", "periscope": "Periscope"}.get(self.source_type, "YouTube")
            display_title = episode_title(e["title"], self.source_type)
            if display_title != e["title"]:
                e["display_title"] = display_title
            e["local"] = bool(e["audio_url"] and hashlib.sha256(e["audio_url"].encode()).hexdigest()[:11] == e["id"])
        remote_urls = {e["audio_url"] for e in episodes if e["audio_url"] and not e["local"]}
        episodes = [e for e in episodes if not e["local"] or e["audio_url"] not in remote_urls]
        with self.lock:
            refreshes = dict(self.refreshes)
        playlist_cache = {"total": len(playlists),
                          "cached": sum(p["id"] in sources for p in playlists),
                          "loading": sum(refreshes.get(p["id"], {}).get("status") == "loading" for p in playlists),
                          "failed": sum(refreshes.get(p["id"], {}).get("status") == "error" for p in playlists)}
        return {"title": self.title, "artwork_url": self.artwork_url, "source_type": self.source_type,
                "episode_date_lookup": self.source_type == "youtube",
                "episodes": episodes, "playlists": playlists, "memberships": memberships,
                "refreshes": refreshes, "sources": sources, "playlist_cache": playlist_cache,
                "feed_url": self.base_url + "/feed.rss"}

    def archive(self, ids, archived):
        if not isinstance(archived, bool) or not isinstance(ids, list) or not 1 <= len(ids) <= 500 or not all(isinstance(i, str) and EPISODE.fullmatch(i) for i in ids):
            raise ValueError("Expected up to 500 episode IDs and a boolean archived value")
        if self.on_archive:
            self.on_archive(ids, archived)
        with self.db() as db:
            db.executemany("UPDATE episodes SET archived=? WHERE id=?", [(archived, i) for i in ids])

    def add_playlist(self, value):
        if self.source_type != "youtube":
            raise ValueError("Playlists are available for YouTube channels only")
        if not isinstance(value, str):
            raise ValueError("Enter a YouTube playlist URL or ID")
        value = value.strip()
        if value.startswith("https://"):
            from urllib.parse import parse_qs
            parts = urlsplit(value)
            if parts.hostname not in ("youtube.com", "www.youtube.com", "m.youtube.com", "music.youtube.com"):
                raise ValueError("Expected a YouTube playlist URL")
            value = parse_qs(parts.query).get("list", [""])[0]
        if not PLAYLIST.fullmatch(value):
            raise ValueError("Expected a YouTube playlist URL or ID")
        if self.on_playlist_added:
            self.on_playlist_added(value)
        with self.db() as db:
            db.execute("INSERT OR IGNORE INTO playlists VALUES(?,?)", (value, "Loading playlist…"))
        self.schedule_refresh(value)
        return value

    def enqueue(self, vid):
        if not isinstance(vid, str) or not EPISODE.fullmatch(vid):
            raise ValueError("Invalid episode ID")
        with self.db() as db:
            e = db.execute("SELECT title FROM episodes WHERE id=?", (vid,)).fetchone()
        if not e:
            raise ValueError("Unknown episode")
        self.scan_audio()
        with self.lock:
            if self.audio_by_id.get(vid) or self.audio_by_title.get(normalized(e["title"])):
                return
            self._queue_download(vid)

    def retry_failed(self):
        queued = 0
        with self.lock:
            self.scan_audio()
            with self.db() as db:
                failed = db.execute("""
                    SELECT jobs.id, episodes.title FROM jobs JOIN episodes USING (id)
                    WHERE jobs.status='error' ORDER BY jobs.updated, jobs.id
                """).fetchall()
            for episode in failed:
                vid = episode["id"]
                if vid in self.busy:
                    continue
                if self.audio_by_id.get(vid) or self.audio_by_title.get(normalized(episode["title"])):
                    self.job(vid, "done")
                elif self._queue_download(vid):
                    queued += 1
        return queued

    def _queue_download(self, vid):
        if vid in self.busy:
            return False
        self.busy.add(vid)
        try:
            self.job(vid, "queued")
            self.pool.submit(self.download, vid)
        except Exception:
            self.busy.discard(vid)
            self.job(vid, "error", "Could not queue the download. Try again.")
            raise
        return True

    def job(self, vid, status, error=None):
        error = safe_log(error) if error else None
        with self.db() as db:
            db.execute("INSERT INTO jobs VALUES(?,?,?,?) ON CONFLICT(id) DO UPDATE SET status=excluded.status,error=excluded.error,updated=excluded.updated", (vid, status, error, time.time()))
        self.record_download(vid, "error" if status == "error" else "info", error or {
            "queued": "Added to the download queue.",
            "downloading": "Download started.",
            "done": "Audio is available in the feed.",
        }.get(status, "Download failed."))

    def record_download(self, vid, level, message):
        with self.db() as db:
            db.execute("INSERT INTO download_logs(id,at,level,message) VALUES(?,?,?,?)",
                       (vid, time.time(), level, safe_log(message)))
            db.execute("""DELETE FROM download_logs WHERE id=? AND seq < (
                SELECT seq FROM download_logs WHERE id=? ORDER BY seq DESC LIMIT 1 OFFSET 99
            )""", (vid, vid))
            db.execute("DELETE FROM download_logs WHERE seq <= (SELECT max(seq)-5000 FROM download_logs)")

    def download_log(self, vid):
        if not isinstance(vid, str) or not EPISODE.fullmatch(vid):
            raise ValueError("Invalid episode ID")
        with self.db() as db:
            job = db.execute("SELECT * FROM jobs WHERE id=?", (vid,)).fetchone()
            if job is None:
                raise ValueError("No download job for this episode")
            entries = [dict(row) for row in db.execute(
                "SELECT at,level,message FROM download_logs WHERE id=? ORDER BY seq", (vid,))]
        # Jobs created before logging was deployed retain their last error.
        error = safe_log(job["error"]) if job["error"] else None
        if error and (not entries or entries[-1]["message"] != error):
            entries.append({"at": job["updated"], "level": "error", "message": error})
        return {"status": job["status"], "entries": entries}

    def download(self, vid):
        try:
            with (self.audio.parent / ".podcaster.lock").open("a") as lock:
                fcntl.flock(lock, fcntl.LOCK_EX)
                self.download_locked(vid)
        except Exception as exc:
            logging.exception("Download failed for %s", vid)
            self.job(vid, "error", str(exc)[-600:])
        finally:
            with self.lock:
                self.busy.discard(vid)

    def download_locked(self, vid):
        try:
            from yt_dlp import YoutubeDL
            self.scan_audio(force=True)
            with self.db() as db:
                episode = db.execute("SELECT title FROM episodes WHERE id=?", (vid,)).fetchone()
            # An automatic update may have downloaded it while this job waited.
            if self.audio_by_id.get(vid) or self.audio_by_title.get(normalized(episode["title"])):
                self.job(vid, "done")
                return
            self.job(vid, "downloading")
            options = {"format": "bestaudio[ext=m4a]/bestaudio/best", "outtmpl": str(self.audio / "%(title)s [%(id)s].%(ext)s"),
                       "noplaylist": True, "quiet": True, "socket_timeout": 30, "retries": 3, "overwrites": False,
                       "js_runtimes": {"deno": {}, "node": {}},
                       "logger": DownloadLogger(lambda level, message: self.record_download(vid, level, message)),
                       "postprocessors": [{"key": "FFmpegExtractAudio", "preferredcodec": "m4a"}, {"key": "FFmpegMetadata"}]}
            def fetch(opts):
                with YoutubeDL(opts) as ydl:
                    info = ydl.extract_info(self.episode_url(vid), download=True)
                    return info, Path(ydl.prepare_filename(info)).with_suffix(".m4a")

            try:
                info, path = fetch(options)
            except Exception as exc:
                if not youtube_needs_login(exc):
                    raise
                cookies = self.youtube_cookies.stream() if self.youtube_cookies else None
                if cookies is None:
                    self.record_download(vid, "info", "YouTube requested sign-in. Optional cookies can be imported in this app.")
                    raise
                self.record_download(vid, "info", "YouTube requested sign-in. Retrying with imported YouTube cookies.")
                with cookies:
                    info, path = fetch(dict(options, cookiefile=cookies))
            if not path.is_file() or not path.stat().st_size:
                raise ValueError("Download did not produce an audio file")
            self.add_to_feed(info, path)
            upload_date = parse_upload_date(info.get("upload_date"))
            if upload_date:
                with self.db() as db:
                    db.execute("UPDATE episodes SET published=? WHERE id=?", (upload_date.strftime("%Y%m%d"), vid))
            # Share the CLI's download archive so future automatic runs skip it.
            archive = self.audio.parent / ".downloaded.txt"
            with archive.open("a") as f:
                f.write(f"youtube {vid}\n")
            self.scan_audio(force=True)
            self.job(vid, "done")
            if self.on_download:
                self.on_download()
        except Exception as exc:
            logging.error("Download failed for %s: %s", vid, safe_log(exc))
            self.job(vid, "error", str(exc))

    def add_to_feed(self, info, path):
        feed = self.audio / "feed.rss"
        # The legacy updater writes this same feed. An optimistic compare prevents
        # overwriting its output if it changes while we prepare our atomic update.
        for attempt in range(5):
            original = feed.read_bytes() if feed.exists() else None
            tree = ET.fromstring(original) if original else ET.Element("rss", version="2.0")
            channel = tree.find("channel")
            if channel is None:
                channel = ET.SubElement(tree, "channel")
                for key, value in (("title", self.title), ("link", self.base_url), ("description", self.title)):
                    ET.SubElement(channel, key).text = value
            url = self.base_url + "/" + quote(path.name, safe="")
            if any(Path(unquote(urlsplit(e.get("url", "")).path)).name == path.name for e in channel.findall("item/enclosure")):
                return
            item = ET.SubElement(channel, "item")
            ET.SubElement(item, "title").text = episode_title(info.get("title") or path.stem, self.source_type)
            if artwork := self.artwork_url:
                set_cover(channel, artwork, rss_url=self.rss_artwork_url)
                set_cover(item, artwork)
            ET.SubElement(item, "description").text = append_upload_date(info.get("description"), info.get("upload_date"))
            # Match the CLI's raw (unescaped) URL when generating its GUID, so
            # rebuilding the feed later does not make this item look new again.
            ET.SubElement(item, "guid", isPermaLink="false").text = hashlib.md5(f"{unquote(self.base_url)}/{path.name}|{path.stat().st_mtime}".encode()).hexdigest()
            ET.SubElement(item, "enclosure", url=url, length=str(path.stat().st_size), type=mimetypes.guess_type(path.name)[0] or "audio/mpeg")
            ET.SubElement(item, "pubDate").text = email.utils.formatdate(path.stat().st_mtime, usegmt=True)
            set_duration(item, info.get("duration"))
            mark_feed_updated(channel)
            temp = feed.with_name(".feed.web.tmp")
            temp.write_bytes(ET.tostring(tree, encoding="utf-8", xml_declaration=True))
            if (feed.read_bytes() if feed.exists() else None) == original:
                temp.replace(feed)
                return
            time.sleep(0.2)
        raise RuntimeError("Feed changed during update; audio saved. Retry after the automatic updater finishes.")


class Transaction:
    def __init__(self, db): self.db = db
    def __enter__(self): return self.db
    def __exit__(self, kind, value, tb):
        try:
            self.db.rollback() if kind else self.db.commit()
        finally:
            self.db.close()


class Handler(BaseHTTPRequestHandler):
    def reply(self, data, status=200, content_type="application/json; charset=utf-8"):
        body = json.dumps(data, ensure_ascii=False).encode() if content_type.startswith("application/json") else data
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Cache-Control", "no-store")
        self.send_header("X-Content-Type-Options", "nosniff")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_HEAD(self):
        path = urlsplit(self.path).path
        if path.startswith(("/periscope/", "/reader/")):
            self.private_media(path)
        else:
            self.send_error(404)

    def private_media(self, path):
        from periscope_source import serve_media
        try:
            catalog = self.server.library.catalog("periscope")
        except ValueError:
            self.send_error(404)
            return
        if path.startswith("/reader/"):
            catalog.serve_reader(self, path.removeprefix("/reader/"))
        else:
            serve_media(self, catalog.audio, unquote(path.removeprefix("/periscope/")))

    def do_GET(self):
        parsed = urlsplit(self.path)
        path = parsed.path
        if path == "/health":
            self.reply({"ok": True})
        elif path.startswith(("/periscope/", "/reader/")):
            self.private_media(path)
        elif path == "/catalog":
            try:
                library = getattr(self.server, "library", None)
                self.reply(library.snapshot(parse_qs(parsed.query).get("podcast", [None])[0]) if library else self.server.catalog.snapshot())
            except ValueError as exc:
                self.reply({"error": str(exc)}, 400)
        elif path == "/download-log":
            query = parse_qs(parsed.query)
            library = getattr(self.server, "library", None)
            try:
                catalog = library.catalog(query.get("podcast", [None])[0]) if library else self.server.catalog
                self.reply(catalog.download_log(query.get("id", [None])[0]))
            except ValueError as exc:
                self.reply({"error": str(exc)}, 400)
        elif path == "/manifest.webmanifest":
            manifest = json.loads(Path(__file__).with_name("manifest.webmanifest").read_text())
            library = getattr(self.server, "library", None)
            if library and library.public_app_path:
                manifest.update(start_url=library.public_app_path, scope=library.public_app_path)
            if library and library.pwa_id:
                manifest["id"] = library.pwa_id
            self.reply(json.dumps(manifest).encode(), content_type="application/manifest+json")
        else:
            self.reply({"error": "Not found"}, 404)

    def do_POST(self):
        # JSON plus this header forces cross-origin requests through a preflight,
        # which this server never permits. Also reject hostile browser origins.
        origin = self.headers.get("Origin")
        host = self.headers.get("X-Forwarded-Host", self.headers.get("Host"))
        if (self.headers.get("X-Podcast-Action") != "1" or
            self.headers.get("Content-Type", "").split(";")[0] != "application/json" or
            (origin and urlsplit(origin).netloc != host) or self.headers.get("Sec-Fetch-Site") == "cross-site"):
            self.reply({"error": "Same-origin JSON request required"}, 403)
            return
        try:
            length = int(self.headers.get("Content-Length", "0"))
            limit = 262144 if self.path == "/youtube-cookies" else 32768
            if not 0 < length <= limit:
                raise ValueError("Invalid request size")
            try:
                data = json.loads(self.rfile.read(length))
            except (UnicodeError, json.JSONDecodeError):
                raise ValueError("Invalid JSON request") from None
            if not isinstance(data, dict):
                raise ValueError("Expected a JSON object")
            library = getattr(self.server, "library", None)
            if self.path == "/youtube-cookies" and library:
                cookies = library.youtube_cookies
                if data.get("remove") is True:
                    cookies.remove()
                else:
                    cookies.import_file(data.get("text"))
                self.reply(cookies.status())
                return
            if self.path == "/retry-failed-downloads":
                queue = library if library else self.server.catalog
                self.reply({"queued": queue.retry_failed()}, 202)
                return
            catalog = library.catalog(data.get("podcast")) if library else self.server.catalog
            if self.path == "/archive":
                catalog.archive(data.get("ids"), data.get("archived"))
            elif self.path == "/download":
                catalog.enqueue(data.get("id"))
            elif self.path == "/episode-date":
                self.reply(catalog.lookup_date(data.get("id")))
                return
            elif self.path == "/refresh":
                catalog.schedule_refresh(data.get("source", "uploads"))
            elif self.path == "/playlist":
                playlist = catalog.add_playlist(data.get("url"))
                self.reply({"ok": True, "id": playlist}, 202)
                return
            elif self.path == "/podcasts" and library:
                identifier = library.add(data.get("url"), excluded=data.get("excluded_from_global"))
                self.reply({"ok": True, "id": identifier}, 201)
                return
            elif self.path == "/auto" and library:
                library.set_auto(data.get("podcast"), data.get("enabled"))
            elif self.path == "/global-exclusion" and library:
                library.set_excluded(data.get("podcast"), data.get("excluded"))
            elif self.path == "/feeds" and library:
                self.reply({"url": library.create_mix(data.get("podcasts"))}, 201)
                return
            else:
                self.reply({"error": "Not found"}, 404)
                return
            self.reply({"ok": True}, 202)
        except (ValueError, TypeError, KeyError) as exc:
            self.reply({"error": str(exc)}, 400)
        except Exception:
            logging.exception("Request failed")
            self.reply({"error": "Server error; please retry."}, 500)


def main():
    logging.basicConfig(level=logging.INFO)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--state", default=os.environ.get("PODCAST_STATE", "~/.local/state/podcast-web"))
    parser.add_argument("--audio-dir", default=os.environ.get("PODCAST_AUDIO_DIR"), required=not os.environ.get("PODCAST_AUDIO_DIR"))
    parser.add_argument("--base-url", default=os.environ.get("PODCAST_BASE_URL"), required=not os.environ.get("PODCAST_BASE_URL"))
    parser.add_argument("--channel", default=os.environ.get("PODCAST_CHANNEL"), required=not os.environ.get("PODCAST_CHANNEL"))
    parser.add_argument("--title", default=os.environ.get("PODCAST_TITLE", "Podcast library"))
    parser.add_argument("--port", type=int, default=int(os.environ.get("PORT", "8812")))
    args = parser.parse_args()
    if not re.fullmatch(r"UC[A-Za-z0-9_-]{22}", args.channel):
        parser.error("Expected a YouTube channel ID")
    catalog = Catalog(Path(args.state).expanduser(), Path(args.audio_dir).expanduser(), args.base_url, args.channel, args.title)
    from library import Library
    library = Library(catalog, Catalog, public_app_path=os.environ.get("PODCAST_APP_PATH"), pwa_id=os.environ.get("PODCAST_PWA_ID"),
                      settings_path=os.environ.get("PODCAST_SETTINGS_FILE"), settings_sync=os.environ.get("PODCAST_SETTINGS_SYNC"))
    server = ThreadingHTTPServer(("127.0.0.1", args.port), Handler)
    server.catalog = catalog
    server.library = library
    for source in ("uploads", "playlists"):
        with catalog.db() as db:
            cached = db.execute("SELECT updated FROM sources WHERE id=?", (source,)).fetchone()
        if not cached or time.time() - cached["updated"] > 21600:
            catalog.schedule_refresh(source)
    library.start()
    server.serve_forever()


if __name__ == "__main__":
    main()
