"""Periscope subscriber audio. Private app playback and signed links for external podcast readers."""
from datetime import datetime
import hmac
import json
import os
import re
import tempfile
import threading
import time
import uuid
import xml.etree.ElementTree as ET
from urllib.parse import unquote, urljoin, urlsplit
from zoneinfo import ZoneInfo

import requests

from presentation import ITUNES, PUBLISHED_COVER, image_bytes
from server import Catalog

ORIGIN = "https://app.periscopepod.com"
POST = re.compile(r"ps_([1-9][0-9]{0,18})")
MAX_AUDIO = 512 * 1024 * 1024


class PeriscopeError(ValueError):
    """Only show messages authored here. Upstream errors can include signed URLs."""


def episode(post):
    if not post["has_audio"] or post["locked"]:
        return None
    identifier = "ps_" + str(post["id"])
    if not POST.fullmatch(identifier):
        raise PeriscopeError("Invalid Periscope episode ID")
    published = datetime.fromisoformat(post["published_at"]).astimezone(ZoneInfo("Asia/Tehran"))
    return {"id": identifier, "title": post["title"], "duration": post["audio_duration"],
            "upload_date": published.strftime("%Y%m%d"), "description": post.get("excerpt") or ""}


class PeriscopeClient:
    def __init__(self, path):
        self.path = path
        self.lock = threading.Lock()
        self.session = requests.Session()
        self.session.headers.update({"Accept": "application/json", "Origin": ORIGIN,
                                     "Referer": ORIGIN + "/", "X-Requested-With": "XMLHttpRequest"})

    def post(self, path, data):
        csrf = self.session.cookies.get_dict().get("XSRF-TOKEN")
        if not csrf:
            raise PeriscopeError("Periscope sign-in needs a fresh session")
        return self.session.post(ORIGIN + path, json=data, timeout=30, allow_redirects=False,
                                 headers={"X-XSRF-TOKEN": unquote(csrf)})

    def authenticate(self):
        try:
            account = json.loads(self.path.read_text())
        except FileNotFoundError:
            raise PeriscopeError("Configure Periscope on the podcast server first") from None
        new_device = "device" not in account
        if new_device:
            account["device"] = str(uuid.uuid4())
        self.session.cookies.clear()
        for name, value in account.get("cookies", {}).items():
            self.session.cookies.set(name, value, domain="app.periscopepod.com")
        user = self.session.get(ORIGIN + "/api/user", timeout=30, allow_redirects=False)
        if user.status_code in (401, 419):
            self.session.cookies.clear()
            csrf = self.session.get(ORIGIN + "/sanctum/csrf-cookie", timeout=30, allow_redirects=False)
            if csrf.status_code not in (200, 204):
                raise PeriscopeError("Periscope sign-in is unavailable")
            user = self.post("/api/login", {"email": account["email"], "password": account["password"]})
        if user.status_code != 200 or user.json()["data"]["email"].casefold() != account["email"].casefold():
            raise PeriscopeError("Periscope could not verify the configured account")
        cookies = self.session.cookies.get_dict()
        if new_device or cookies != account.get("cookies"):
            account["cookies"] = cookies
            output = tempfile.NamedTemporaryFile(mode="w", dir=self.path.parent, delete=False)
            try:
                with output:
                    json.dump(account, output)
                os.replace(output.name, self.path)
            finally:
                if os.path.exists(output.name):
                    os.unlink(output.name)
        return account["device"]

    def get(self, path, **params):
        response = self.session.get(ORIGIN + path, params=params, timeout=30, allow_redirects=False)
        if response.status_code == 409:
            raise PeriscopeError("Periscope is playing on another device. Retry when playback stops.")
        if response.status_code in (401, 403, 419):
            raise PeriscopeError("Check the Periscope sign-in and subscription")
        if response.status_code not in (200, 202):
            raise PeriscopeError(f"Periscope returned HTTP {response.status_code}")
        return response

    def entries(self):
        with self.lock:
            self.authenticate()
            entries = {}
            for page in range(1, 501):
                result = self.get("/api/posts", page=page).json()
                meta = result["meta"]
                if meta["current_page"] != page:
                    raise PeriscopeError("Unexpected Periscope page")
                for post in result["data"]:
                    if post["has_audio"] and post["locked"]:
                        raise PeriscopeError("Periscope audio is locked. Check the subscription.")
                    if entry := episode(post):
                        entries[entry["id"]] = entry
                if page == meta["last_page"]:
                    return list(entries.values())
            raise PeriscopeError("Periscope exceeded its catalog page limit")

    def download(self, identifier, target):
        match = POST.fullmatch(identifier)
        if not match:
            raise PeriscopeError("Invalid Periscope episode")
        with self.lock:
            device = self.authenticate()
            path = "/api/posts/" + match[1]
            entry = episode(self.get(path).json()["data"])
            if not entry or entry["id"] != identifier:
                raise PeriscopeError("Periscope audio is unavailable for this account")
            acquired = False
            try:
                for _ in range(30):
                    response = self.get(path + "/audio", device=device)
                    acquired = True
                    if response.status_code == 200:
                        save_audio(response.json()["url"], target)
                        return entry
                    time.sleep(2)
                raise PeriscopeError("Periscope is still preparing this episode. Retry later.")
            finally:
                if acquired:
                    try:
                        self.post("/api/playback/release", {"device": device})
                    except (requests.RequestException, PeriscopeError):
                        pass


def save_audio(url, target):
    # Signed media links are self-contained. Never forward the login session to the CDN.
    for _ in range(4):
        parts = urlsplit(url)
        host = parts.hostname or ""
        if (parts.scheme != "https" or parts.username is not None or parts.port not in (None, 443)
                or not (host == "app.periscopepod.com" or host.endswith(".parspack.net"))):
            raise PeriscopeError("Unexpected Periscope audio host")
        with requests.get(url, stream=True, timeout=60, allow_redirects=False) as response:
            if response.is_redirect:
                url = urljoin(url, response.headers["Location"])
                continue
            mime = response.headers.get("Content-Type", "").split(";")[0]
            if response.status_code != 200 or mime not in ("audio/mpeg", "audio/mp3"):
                raise PeriscopeError("Periscope did not return MP3 audio")
            size = int(response.headers.get("Content-Length", 0))
            with target.open("wb") as output:
                for chunk in response.iter_content(128 * 1024):
                    if output.tell() + len(chunk) > MAX_AUDIO:
                        raise PeriscopeError("Periscope audio exceeds the download limit")
                    output.write(chunk)
                if not output.tell() or (size and size != output.tell()):
                    raise PeriscopeError("Incomplete Periscope audio")
            return
    raise PeriscopeError("Too many Periscope audio redirects")


class PeriscopeCatalog(Catalog):
    source_type = "periscope"
    channel_url = ORIGIN + "/"

    def __init__(self, *args, credentials, reader_host, **kwargs):
        super().__init__(*args, **kwargs)
        self.client = PeriscopeClient(credentials)
        self.reader_base = f"https://{reader_host}/podcast-reader"
        self.reader_key = credentials.with_name("periscope-feed.key")

    def signing_key(self):
        try:
            key = self.reader_key.read_bytes()
        except FileNotFoundError:
            return None
        return key if len(key) == 32 else None

    @staticmethod
    def signature(key, name):
        return hmac.digest(key, name.encode(), "sha256").hex()

    def reader_url(self, key, name):
        return f"{self.reader_base}/{self.signature(key, name)}/{name}"

    def snapshot(self):
        data = super().snapshot()
        if key := self.signing_key():
            data["feed_url"] = self.reader_url(key, "feed.rss")
            data["private_reader"] = True
        return data

    def reader_feed(self, key):
        # Rewrite a copy so credentials never land in the stored feed or its GUIDs.
        root = ET.parse(self.audio / "feed.rss").getroot()
        channel = root.find("channel")
        ET.SubElement(channel, ITUNES + "block").text = "Yes"
        ET.SubElement(channel, "language").text = "fa"
        for enclosure in channel.iter("enclosure"):
            name = unquote(urlsplit(enclosure.get("url")).path.rsplit("/", 1)[-1])
            match = re.fullmatch(r"Audio \[ps_([1-9][0-9]{0,18})\]\.mp3", name)
            if not match:
                raise PeriscopeError("Unexpected Periscope enclosure")
            enclosure.set("url", self.reader_url(key, match[1] + ".mp3"))
        for image in channel.iter(ITUNES + "image"):
            name = urlsplit(image.get("href")).path.rsplit("/", 1)[-1]
            image.set("href", self.reader_url(key, name))
        for url in channel.findall("image/url"):
            name = urlsplit(url.text).path.rsplit("/", 1)[-1]
            url.text = self.reader_url(key, name)
        return ET.tostring(root, encoding="utf-8", xml_declaration=True)

    def serve_reader(self, handler, name):
        key = self.signing_key()
        token = handler.headers.get("X-Podcast-Token", "")
        if (not key or not re.fullmatch(r"[a-f0-9]{64}", token)
                or not hmac.compare_digest(token, self.signature(key, name))):
            handler.send_error(404)
            return
        if name == "feed.rss":
            body = self.reader_feed(key)
            handler.send_response(200)
            handler.send_header("Content-Type", "application/rss+xml; charset=utf-8")
            handler.send_header("Content-Length", str(len(body)))
            handler.send_header("Cache-Control", "private, no-store")
            handler.end_headers()
            if handler.command != "HEAD":
                handler.wfile.write(body)
            return
        match = re.fullmatch(r"([1-9][0-9]{0,18})\.mp3", name)
        if match:
            name = f"Audio [ps_{match[1]}].mp3"
        elif not PUBLISHED_COVER.fullmatch(name):
            handler.send_error(404)
            return
        serve_media(handler, self.audio, name)

    def channel_picture(self):
        return image_bytes(ORIGIN + "/icons/apple-icon-180x180.png", host_suffix="periscopepod.com")

    def episode_url(self, identifier):
        return ORIGIN + "/#/posts/" + identifier.removeprefix("ps_")

    def recent_entries(self):
        try:
            return self.client.entries()
        except PeriscopeError:
            raise
        except Exception:
            raise PeriscopeError("Could not read the Periscope catalog. Retry later.") from None

    def refresh(self, source):
        try:
            if source != "uploads":
                raise PeriscopeError("Periscope only supports the episode catalog")
            entries = self.recent_entries()
            with self.db() as db:
                db.execute("DELETE FROM membership WHERE playlist='uploads'")
                for position, entry in enumerate(entries):
                    self.upsert_episode(db, entry)
                    db.execute("INSERT INTO membership VALUES('uploads',?,?)", (entry["id"], position))
                db.execute("INSERT OR REPLACE INTO sources VALUES('uploads',?)", (time.time(),))
            result = {"status": "ready", "error": None}
        except Exception as exc:
            message = str(exc) if isinstance(exc, PeriscopeError) else "Could not update Periscope episodes"
            result = {"status": "error", "error": message}
        with self.lock:
            self.refreshes[source] = result

    def download_locked(self, identifier):
        if not POST.fullmatch(identifier):
            raise PeriscopeError("Invalid Periscope episode")
        path = self.audio / f"Audio [{identifier}].mp3"
        temporary = path.with_suffix(".mp3.part")
        self.job(identifier, "downloading")
        try:
            entry = self.client.download(identifier, temporary)
            temporary.replace(path)
            try:
                self.add_to_feed(entry, path)
            except Exception:
                # A file without an RSS item would make the queue skip the retry.
                path.unlink(missing_ok=True)
                raise
            with self.db() as db:
                self.upsert_episode(db, entry)
            self.scan_audio(force=True)
            self.job(identifier, "done")
        except Exception as exc:
            message = str(exc) if isinstance(exc, PeriscopeError) else "Periscope download failed. Retry later."
            self.job(identifier, "error", message)
        finally:
            temporary.unlink(missing_ok=True)


def serve_media(handler, directory, name):
    """Serve only published files, with byte ranges for seeking."""

    if name == "feed.rss":
        mime = "application/rss+xml"
    elif PUBLISHED_COVER.fullmatch(name):
        mime = "image/jpeg"
    elif re.fullmatch(r"Audio \[ps_[1-9][0-9]{0,18}\]\.mp3", name):
        mime = "audio/mpeg"
    else:
        handler.send_error(404)
        return
    try:
        stream = (directory / name).open("rb")
    except FileNotFoundError:
        handler.send_error(404)
        return
    with stream:
        size = os.fstat(stream.fileno()).st_size
        start, end = 0, size - 1
        requested = handler.headers.get("Range")
        if requested:
            match = re.fullmatch(r"bytes=([0-9]{0,20})-([0-9]{0,20})", requested)
            if match and match[1]:
                start = int(match[1])
                end = min(end, int(match[2])) if match[2] else end
            elif match and match[2]:
                start = max(0, size - int(match[2]))
            else:
                start = size
            if start > end:
                handler.send_response(416)
                handler.send_header("Content-Range", f"bytes */{size}")
                handler.end_headers()
                return
        handler.send_response(206 if requested else 200)
        if requested:
            handler.send_header("Content-Range", f"bytes {start}-{end}/{size}")
        handler.send_header("Accept-Ranges", "bytes")
        handler.send_header("Content-Type", mime)
        handler.send_header("Cache-Control", "private, no-store")
        handler.send_header("X-Content-Type-Options", "nosniff")
        remaining = end - start + 1
        handler.send_header("Content-Length", str(remaining))
        handler.end_headers()
        if handler.command == "HEAD":
            return
        stream.seek(start)
        try:
            while remaining:
                chunk = stream.read(min(remaining, 128 * 1024))
                if not chunk:
                    break
                handler.wfile.write(chunk)
                remaining -= len(chunk)
        except (BrokenPipeError, ConnectionResetError):
            pass
