#!/usr/bin/env python

"""telegram-send
Usage:
  tsend.py poll [--] <receiver> <question> [--option=<option>]... [--option-json=<json>]... [--options-parse-mode=<mode>] [--allow-multiple] [--allow-adding-options | --no-adding-options] [--poll-type=<type>] [--correct-index=<index>] [--explanation=<text>] [--open-period=<seconds>] [--close-date=<timestamp>] [--close-in=<when>] [--anonymous] [--disable-notification] [-v...] [--lock-timeout=<seconds>] [--lock-path=<lockpath>]
  tsend.py delete [-v...] [--lock-timeout=<seconds>] [--lock-path=<lockpath>] [--] <receiver> <message_id>...
  tsend.py edit [--parse-mode=<parser>] [-v...] [--lock-timeout=<seconds>] [--lock-path=<lockpath>] [--] <receiver> <message_id> <message>
  tsend.py [--file=<file>]... [--no-album --force-document --link-preview --parse-mode=<parser> --print-ids] [--max-parts=<count>] [-v...] [--lock-timeout=<seconds>] [--lock-path=<lockpath>] [--album | --no-album] [--] <receiver> <message>
  tsend.py (-h | --help)
  tsend.py --version

Options:
  Global:
    -v  Increase verbosity. Repeat for more detail (e.g., -vv).
    -h --help  Show this screen.
    --version  Show version.
    --lock-timeout <seconds>  How long to wait for lock file to be released, in seconds [default: 30].
    --lock-path <lockpath>  Path to lock file.

  Message command:
    -f <file> --file=<file>  Attach a file. Short classic text is its caption. Rich text and longer captions are sent first, and the files reply to them. Repeat to send multiple files.
    --force-document  Send attachments as documents.
    --link-preview  Show a preview of web links.
    --parse-mode <parser>  Which parser to use for the message: "markdown" or "md" (what an omitted flag means), "html", "none", or "rich".
        "rich" sends a rich message, whose Markdown Telegram parses itself: headings, tables, task lists, LaTeX, footnotes and <details>.
        Long text splits at block boundaries in every mode (4000 characters for classic text, 32768 characters and 500 blocks for rich).
        Bots need nothing extra, but user accounts need Premium. The Telethon backend needs Telethon 1.44 or newer; the Bot API backend (TSEND_BACKEND=2) needs no upgrade.
    --max-parts <count>  Beyond this many message parts, send the text as one file. Defaults to TSEND_MAX_PARTS or 3. Use 0 for no cap.
    --album  Group compatible files as an album (the default).
    --no-album  Do not send files as an album.
    --print-ids  Print the id of every message sent, one per line, on stdout. These are what the delete and edit commands take.

  Delete command:
    Deletes the given messages. Exits non-zero unless every one of them was deleted. Bots can only delete messages sent less than 48 hours ago, even as admins.

  Edit command:
    Replaces the text of one message (parse mode as for sending). Editing a message to the text it already has counts as success.
    With the rich parse mode, pass the whole new Markdown: Telegram never returns a rich message's source, so there is nothing to patch.

  Poll command:
    --option <option>  Adds an option to the poll. Use multiple times for more options. Markdown links are parsed by default. (poll command)
    --option-json <json>  Adds a rich Bot API InputPollOption JSON object. Use multiple times for more options. (poll command)
    --options-parse-mode <mode>  How to parse --option values: "markdown" or "plain". [default: markdown]
    -m --allow-multiple  Allow voters to pick more than one option. (poll command)
    --allow-adding-options  Allow users to add answer options after poll creation; off by default. (poll command)
    --no-adding-options  Explicitly keep user-added answer options disabled. (poll command)
    --poll-type <type>  Poll type, either "regular" or "quiz". [default: regular]
    --correct-index <index>  Zero-based index of the correct option for quiz polls.
    --explanation <text>  Explanation shown after answering a quiz poll.
    --open-period <seconds>  Auto-close the poll after this many seconds (5-600).
    --close-date <timestamp>  Unix timestamp when the poll should close. Prefix with @ for UTC epoch or + for relative seconds.
    --close-in <when>  Human-readable relative time (local timezone), e.g. "15m", "2h", "tomorrow 9am".
    --anonymous  Send the poll anonymously (default is public voters).
    --disable-notification  Send poll without a push notification.

Examples:
  tsend.py some_friend "I love you ^_^" --file ~/pics/big_heart.png
  tsend.py poll --option '5 PM' --option '6 PM' -- some_friend "When should we play?"
  tsend.py poll --allow-adding-options --option '5 PM' --option '6 PM' -- some_friend "When should we play?"
  tsend.py poll --option 'hello [world](https://example.com)' --option 'plain option' -- some_friend "Pick one"
  tsend.py --print-ids -- some_channel "draft"    # prints e.g. 42
  tsend.py edit -- some_channel 42 "final"
  tsend.py delete -- some_channel 42
  tsend.py --parse-mode=rich --max-parts=0 --print-ids -- some_friend "$(< notes.md)"
  tsend.py --parse-mode=rich --file=chart.png -- some_friend "$(< notes.md)"

Dependencies:
  pip install -U pynight IPython aiofile docopt PySocks telethon python-telegram-bot dateparser

Created by Fereidoon Mehri. I release my contribution to this program to the public domain (CC0).
"""
from docopt import docopt
from bisect import bisect_left, bisect_right
from collections import deque
from html import unescape
from itertools import accumulate
from typing import NamedTuple
from bs4 import BeautifulSoup
from urllib.parse import urlparse
from urllib.request import urlopen
import mimetypes
import tempfile
import json
import os
from os import getenv
import sys
import asyncio
import traceback
from pathlib import Path
import asyncio
from IPython import embed
import re
from datetime import datetime, timezone
import dateparser
from pynight.common_proxy import pysocks_proxy_from_env
from pynight.common_lock_async import (
    lock_acquire,
    lock_release,
)

try:
    from icecream import ic, colorize as ic_colorize

    ic.configureOutput(outputFunction=lambda s: print(ic_colorize(s)))
except ImportError:
    ic = lambda *a: None if not a else (a[0] if len(a) == 1 else a)


# import logging
# logging.basicConfig(level=logging.DEBUG)


# os.chdir(os.path.dirname(os.path.realpath(sys.argv[0]))) #Changes pwd to real path, useful for using symlinks for the script.
# This behavior was disabled because it made sending files inconvenient.
api_id = getenv("TELEGRAM_API_ID", None)
api_hash = getenv("TELEGRAM_API_HASH", None)
token = getenv("TSEND_TOKEN", None)
backend = getenv("TSEND_BACKEND", None)
#: backend 2: ptb (python-telegram-bot)
if backend is not None:
    backend = int(backend)

#: Telethon session file; only used by backend 1, as the Bot API backend is
#: stateless. See [agfi:tsend-main] for injecting a different account's session.
session_path = getenv("TELEGRAM_SESSION", None)

# ic(token, backend)
if not ((backend == 2 and token) or (api_id and api_hash and token and backend)):
    with open(str(Path.home()) + "/.telegram-config") as f:
        api_id = int(f.readline())
        api_hash = f.readline().rstrip()
        token = f.readline().rstrip()
        backend = int(f.readline())

# print(f"id: {api_id} hash: {api_hash} token: {token} backend: {backend}")


def p2int(p):
    try:
        return int(p)
    except:
        return p


def normalize_destination(destination):
    destination = str(destination or "").strip()
    if not destination:
        raise SystemExit("Destination cannot be empty.")
    return destination


def sanitize_telegram_html(message):
    allowed_tags = ["b", "i", "u", "s", "code", "pre", "a"]

    soup = BeautifulSoup(message, "html.parser")
    saved_images = []

    # Save images to temp files
    for img_tag in soup.find_all("img"):
        img_url = img_tag["src"]

        # Determine the file extension from the URL or from the content-type
        file_extension = os.path.splitext(urlparse(img_url).path)[1]
        if not file_extension:
            response = urlopen(img_url)
            content_type = response.headers.get("content-type")
            file_extension = mimetypes.guess_extension(content_type)
            img_data = response.read()
        else:
            with urlopen(img_url) as response:
                img_data = response.read()

        with tempfile.NamedTemporaryFile(
            delete=False, suffix=file_extension
        ) as tmp_file:
            tmp_file.write(img_data)
            saved_images.append(tmp_file.name)

        img_tag.decompose()  # Remove the img tag

    # Remove all tags that are not in the allowed list
    for tag in soup.find_all(True):
        if tag.name not in allowed_tags:
            tag.unwrap()

    # Special case: Ensure 'a' tags have 'href' attribute
    for a_tag in soup.find_all("a"):
        if "href" not in a_tag.attrs:
            a_tag.unwrap()

    return dict(
        html=str(soup),
        image_files=saved_images,
    )


def _local_now():
    return datetime.now().astimezone()


def _close_date_dt_from_ts(close_date_ts):
    return datetime.fromtimestamp(close_date_ts, tz=timezone.utc)


def _parse_close_date_raw(close_date_raw):
    raw = str(close_date_raw or "").strip()
    if not raw:
        raise SystemExit("--close-date cannot be empty.")

    if raw.startswith("@"):
        ts_raw = raw[1:].strip()
        if not ts_raw.isdigit():
            raise SystemExit("--close-date @<epoch> must be an integer.")
        return int(ts_raw)

    if raw.startswith("+"):
        seconds_raw = raw[1:].strip()
        if not seconds_raw.isdigit():
            raise SystemExit("--close-date +<seconds> must be an integer.")
        return int(_local_now().timestamp()) + int(seconds_raw)

    try:
        return int(raw)
    except ValueError:
        raise SystemExit(
            "--close-date must be a Unix timestamp (integer), @<epoch>, or +<seconds>."
        )


def _parse_close_in_raw(close_in_raw):
    raw = str(close_in_raw or "").strip()
    if not raw:
        raise SystemExit("--close-in cannot be empty.")

    base = _local_now()
    if raw.isdigit():
        return int(base.timestamp()) + int(raw)

    candidate = raw
    if re.fullmatch(
        r"\d+\s*[smhdw]",
        raw,
        flags=re.IGNORECASE,
    ) or re.fullmatch(
        r"\d+\s*(seconds|minutes|hours|days|weeks)",
        raw,
        flags=re.IGNORECASE,
    ):
        candidate = f"in {raw}"

    settings = dict(
        RELATIVE_BASE=base,
        PREFER_DATES_FROM="future",
        RETURN_AS_TIMEZONE_AWARE=True,
    )
    parsed = dateparser.parse(candidate, settings=settings)
    if parsed is None and candidate != raw:
        parsed = dateparser.parse(raw, settings=settings)
    if parsed is None:
        raise SystemExit(
            "--close-in could not be parsed. Examples: 15m, 2h, tomorrow 9am."
        )

    if parsed.tzinfo is None:
        parsed = parsed.replace(tzinfo=base.tzinfo)

    return int(parsed.timestamp())


POLL_QUESTION_MAX_CHARS = 300
POLL_OPTION_MIN_COUNT = 2
# Telegram Bot API currently allows up to 12 poll options.  python-telegram-bot
# 20.8 still reports Poll.MAX_OPTION_NUMBER == 10, so keep the current Bot API
# limit here until the local dependency catches up.
POLL_OPTION_MAX_COUNT = 12
POLL_OPTION_MAX_CHARS = 100


_MARKDOWN_LINK_RE = re.compile(r"\[([^\]\n]+)\]\((https?://[^\s)]+)\)")


def _utf16_len(text):
    return len(str(text).encode("utf-16-le")) // 2


def _poll_option_text(option):
    return str(option.get("text") or "")


def _parse_markdown_poll_option(raw):
    raw = str(raw)
    media = None

    def replace(match):
        nonlocal media
        label = match.group(1)
        url = match.group(2)
        if media is None:
            media = dict(type="link", url=url, text_url_entity=True)
        return label

    text = _MARKDOWN_LINK_RE.sub(replace, raw).strip()
    option = dict(text=text)
    if media:
        option["media"] = media
    return option


def _normalize_poll_option_json(raw):
    try:
        option = json.loads(raw)
    except json.JSONDecodeError as e:
        raise SystemExit(f"--option-json is not valid JSON: {e}")

    if not isinstance(option, dict):
        raise SystemExit("--option-json must be a JSON object.")

    option = dict(option)
    option["text"] = str(option.get("text") or "").strip()
    media = option.get("media")
    if media is not None and not isinstance(media, dict):
        raise SystemExit("--option-json media must be a JSON object when supplied.")
    return option


def _parse_poll_options(arguments):
    parse_mode = (arguments.get("--options-parse-mode") or "markdown").strip().lower()
    if parse_mode not in {"markdown", "plain"}:
        raise SystemExit('--options-parse-mode must be either "markdown" or "plain".')

    options = []
    for raw in arguments.get("--option") or []:
        raw = str(raw).strip()
        if not raw:
            continue
        if parse_mode == "markdown":
            options.append(_parse_markdown_poll_option(raw))
        else:
            options.append(dict(text=raw))

    for raw in arguments.get("--option-json") or []:
        options.append(_normalize_poll_option_json(raw))

    return options, parse_mode


def _warn_addable_poll_full(options):
    if len(options) == POLL_OPTION_MAX_COUNT:
        print(
            "Warning: --allow-adding-options is enabled, but this poll already "
            f"has {POLL_OPTION_MAX_COUNT}/{POLL_OPTION_MAX_COUNT} options; "
            "users cannot add more options unless you start with fewer options.",
            file=sys.stderr,
        )


def _validate_poll_options(question, options):
    question_len = len(question)
    if question_len > POLL_QUESTION_MAX_CHARS:
        raise SystemExit(
            f"Poll question is too long: {question_len}/{POLL_QUESTION_MAX_CHARS} characters."
        )

    if len(options) < POLL_OPTION_MIN_COUNT:
        raise SystemExit("Polls require at least two non-empty options.")
    if len(options) > POLL_OPTION_MAX_COUNT:
        raise SystemExit(
            f"Polls support at most {POLL_OPTION_MAX_COUNT} options; got {len(options)}."
        )

    for idx, option in enumerate(options):
        text = _poll_option_text(option)
        text_len = len(text)
        if text_len == 0:
            raise SystemExit(f"Poll option {idx} cannot be empty after parsing.")
        if text_len > POLL_OPTION_MAX_CHARS:
            raise SystemExit(
                f"Poll option {idx} is too long after parsing: "
                f"{text_len}/{POLL_OPTION_MAX_CHARS} characters: {text!r}"
            )


def _bot_api_poll_options(options):
    if any("media" in option or set(option.keys()) != {"text"} for option in options):
        return options
    return [_poll_option_text(option) for option in options]


def _poll_options_have_media(options):
    return any(option.get("media") for option in options)


def _poll_options_need_rich_bot_api(options):
    return any(option.get("media") for option in options)


def _telethon_input_media_from_bot_media(media, types):
    media_type = str(media.get("type") or "").strip().lower()

    if media_type == "link":
        url = str(media.get("url") or "").strip()
        if not url:
            raise SystemExit("Poll option link media requires a non-empty url.")
        return types.InputMediaWebPage(url=url)

    if media_type == "location":
        try:
            lat = float(media["latitude"])
            lon = float(media["longitude"])
        except (KeyError, TypeError, ValueError):
            raise SystemExit("Poll option location media requires latitude and longitude.")
        return types.InputMediaGeoPoint(
            geo_point=types.InputGeoPoint(lat=lat, long=lon)
        )

    if media_type == "venue":
        try:
            lat = float(media["latitude"])
            lon = float(media["longitude"])
        except (KeyError, TypeError, ValueError):
            raise SystemExit("Poll option venue media requires latitude and longitude.")
        return types.InputMediaVenue(
            geo_point=types.InputGeoPoint(lat=lat, long=lon),
            title=str(media.get("title") or ""),
            address=str(media.get("address") or ""),
            provider="",
            venue_id=str(media.get("foursquare_id") or media.get("google_place_id") or ""),
            venue_type=str(media.get("foursquare_type") or media.get("google_place_type") or ""),
        )

    media_value = str(media.get("media") or "").strip()
    if media_type == "photo" and media_value.startswith(("http://", "https://")):
        return types.InputMediaPhotoExternal(url=media_value)

    if media_type in {"video", "animation"} and media_value.startswith(("http://", "https://")):
        attrs = []
        if media_type == "animation":
            attrs.append(types.DocumentAttributeAnimated())
        else:
            attrs.append(
                types.DocumentAttributeVideo(
                    duration=float(media.get("duration") or 0),
                    w=int(media.get("width") or 0),
                    h=int(media.get("height") or 0),
                    supports_streaming=True,
                )
            )
        return types.InputMediaDocumentExternal(
            url=media_value,
            video_cover=None,
            video_timestamp=media.get("start_timestamp"),
        )

    if media_type in {"photo", "video", "animation", "sticker", "live_photo"}:
        raise SystemExit(
            f"Telethon poll option media type {media_type!r} currently supports HTTP URLs "
            "for photo/video/animation only; use TSEND_BACKEND=2 for full Bot API rich poll options."
        )

    raise SystemExit(f"Unsupported poll option media type: {media_type!r}")


async def _telethon_message_media_from_bot_media(client, peer, media, types, functions):
    media_type = str(media.get("type") or "").strip().lower()
    if media_type == "link":
        url = str(media.get("url") or "").strip()
        if not url:
            raise SystemExit("Poll option link media requires a non-empty url.")
        return types.MessageMediaWebPage(
            webpage=types.WebPagePending(id=0, date=None, url=url)
        )

    input_media = _telethon_input_media_from_bot_media(media, types)
    uploaded = await client(functions.messages.UploadMediaRequest(peer=peer, media=input_media))
    return uploaded


def _parse_verbosity(arguments):
    raw = arguments.get("-v")
    if isinstance(raw, bool):
        count = 1 if raw else 0
    elif isinstance(raw, int):
        count = raw
    elif isinstance(raw, (list, tuple)):
        count = len(raw)
    else:
        count = 0
    return 1 + count


def parse_poll_arguments(arguments):
    question = (arguments.get("<question>") or "").strip()
    if not question:
        raise SystemExit("Poll question cannot be empty.")

    options, options_parse_mode = _parse_poll_options(arguments)
    _validate_poll_options(question, options)

    poll_type = (arguments.get("--poll-type") or "regular").strip().lower()
    if poll_type not in {"regular", "quiz"}:
        raise SystemExit("Poll type must be either 'regular' or 'quiz'.")

    allow_multiple = bool(arguments.get("--allow-multiple"))
    if poll_type == "quiz" and allow_multiple:
        raise SystemExit("Quiz polls cannot allow multiple answers.")

    allow_adding_options = bool(arguments.get("--allow-adding-options"))
    if allow_adding_options and poll_type == "quiz":
        raise SystemExit("--allow-adding-options is not supported for quiz polls.")
    if allow_adding_options:
        _warn_addable_poll_full(options)

    correct_index_raw = arguments.get("--correct-index")
    correct_index = None
    if correct_index_raw is not None:
        try:
            correct_index = int(correct_index_raw)
        except ValueError:
            raise SystemExit("--correct-index must be an integer.")

    if poll_type == "quiz":
        if correct_index is None:
            raise SystemExit("Quiz polls require --correct-index.")
        if not 0 <= correct_index < len(options):
            raise SystemExit("--correct-index must reference an existing option.")
    elif correct_index is not None:
        raise SystemExit("--correct-index is only valid for quiz polls.")

    explanation = arguments.get("--explanation")
    if explanation and poll_type != "quiz":
        raise SystemExit("--explanation can only be used with quiz polls.")

    open_period_raw = arguments.get("--open-period")
    open_period = None
    if open_period_raw is not None:
        try:
            open_period = int(open_period_raw)
        except ValueError:
            raise SystemExit("--open-period must be an integer.")
        if not 5 <= open_period <= 600:
            raise SystemExit("--open-period must be between 5 and 600 seconds.")

    close_date_raw = arguments.get("--close-date")
    close_in_raw = arguments.get("--close-in")
    close_date_ts = None
    close_date_dt = None

    if open_period is not None and (close_date_raw is not None or close_in_raw is not None):
        raise SystemExit("Use only one of --open-period, --close-date, or --close-in.")
    if close_date_raw is not None and close_in_raw is not None:
        raise SystemExit("Use only one of --open-period, --close-date, or --close-in.")

    if close_date_raw is not None:
        close_date_ts = _parse_close_date_raw(close_date_raw)
        close_date_dt = _close_date_dt_from_ts(close_date_ts)

    if close_in_raw is not None:
        close_date_ts = _parse_close_in_raw(close_in_raw)
        close_date_dt = _close_date_dt_from_ts(close_date_ts)

    is_anonymous = bool(arguments.get("--anonymous"))
    if allow_adding_options and is_anonymous:
        raise SystemExit("--allow-adding-options is not supported for anonymous polls.")

    poll_data = dict(
        chat_id=p2int(normalize_destination(arguments.get("<receiver>"))),
        question=question,
        options=options,
        bot_api_options=_bot_api_poll_options(options),
        options_parse_mode=options_parse_mode,
        poll_type=poll_type,
        allow_multiple=allow_multiple,
        correct_index=correct_index,
        explanation=explanation,
        open_period=open_period,
        close_date_ts=close_date_ts,
        close_date_dt=close_date_dt,
        is_anonymous=is_anonymous,
        allow_adding_options=allow_adding_options,
        disable_notification=bool(arguments.get("--disable-notification")),
    )

    return poll_data


class SendFailed(Exception):
    """Raised when a send has definitively failed, so the caller can exit non-zero."""


def is_permanent_error(e):
    """True for errors that no amount of retrying will fix.

    Retrying these used to burn max_retries * sleep seconds in complete silence
    before giving up (and then still exiting 0)."""
    if isinstance(e, ValueError):
        #: Telethon raises a bare ValueError ("Could not find the input entity for
        #: ...") when a peer cannot be resolved at all. Retrying never helps; the
        #: caller tries a cache refresh once first, and gives up if that fails too.
        return True

    return type(e).__name__ in (
        "ChannelInvalidError",
        "ChannelPrivateError",
        "PeerIdInvalidError",
        "ChatWriteForbiddenError",
        "UserIsBlockedError",
        "InputUserDeactivatedError",
    )


async def refresh_entity(client, receiver, verbosity=1):
    """Re-resolve `receiver` against the server and refresh the session's entity cache.

    Telethon caches an access_hash per entity in the session database, and access
    hashes are per-account. A hash left over from a different account (or an old
    login) makes the server answer CHANNEL_INVALID forever, even though the peer is
    perfectly reachable. Asking for the entity re-resolves it and writes the correct
    hash back."""
    try:
        entity = await client.get_entity(receiver)
        if verbosity >= 1:
            print(
                f"Refreshed stale entity cache for {receiver}.", file=sys.stderr
            )
        return entity
    except Exception as e:
        if verbosity >= 1:
            print(f"Could not re-resolve {receiver}: {e}", file=sys.stderr)
        return None


async def handle(e, attempt, max_retries, verbosity):
    #: Errors are surfaced at the default verbosity. They used to be visible only at
    #: `-vv`, which turned a permanent failure into a silent multi-minute stall.
    print(f"Error sending (attempt {attempt + 1}/{max_retries}): {e}", file=sys.stderr)
    if verbosity >= 2:
        traceback.print_exc()

    if attempt == max_retries - 1:  # if it's the last attempt
        print(f"Failed after {max_retries} attempts.", file=sys.stderr)
    else:
        #: Exponential backoff, capped. A flat 10s * 30 attempts meant a five-minute
        #: hang for a caller that just wanted to post a notification.
        await asyncio.sleep(min(2 ** attempt, 30))


def record_sent(sent_ids, sent):
    """Appends the id of every message in `sent` (a message, a list of them, or None)
    to `sent_ids`, when the caller asked for ids at all."""
    if sent_ids is None or sent is None:
        return
    if isinstance(sent, (list, tuple)):
        for m in sent:
            record_sent(sent_ids, m)
        return
    if isinstance(sent, int) and not isinstance(sent, bool):
        #: Raw sends know only the id.
        sent_ids.append(sent)
        return
    #: Telethon messages carry `id`, PTB ones `message_id`.
    message_id = getattr(sent, "message_id", None)
    if message_id is None:
        message_id = getattr(sent, "id", None)
    if message_id is not None:
        sent_ids.append(message_id)


class RichBlockLimit(SendFailed):
    pass


def rich_block_limit(error):
    if error is None:
        return False
    name = re.sub(r"(?<=[a-z])(?=[A-Z])", " ", type(error).__name__)
    message = f"{name} {error} {getattr(error, 'message', '')}".lower().replace("_", " ")
    return re.search(
        r"too many (?:\w+ )*blocks\b|\bblocks? (?:count )?(?:too many|limit|is too (?:big|large))",
        message,
    ) is not None


async def send_sequence(
    message, mode, *, send_part, send_files, files, force_document,
    max_parts, sent_ids, source, bot_api=False, caption_limit=1024,
):
    if files and mode != "rich":
        _, sizes, _ = _split_metrics(message, mode, bot_api)
        if sizes[-1] <= caption_limit:
            await send_files(files, message, mode, force_document, None)
            return

    plan = split_message(message, mode, bot_api=bot_api)
    parts = deque(plan or ())
    use_file = plan is None
    reply_to = None
    delivered = 0
    while parts and (not max_parts or delivered + len(parts) <= max_parts):
        part = parts.popleft()
        try:
            sent = await send_part(part, reply_to)
        except RichBlockLimit:
            split = split_message(part, mode, bisect=True)
            if split is None:
                use_file = True
                break
            parts.extendleft(reversed(split))
            continue
        ids = []
        record_sent(ids, sent)
        record_sent(sent_ids, ids)
        delivered += 1
        if ids:
            reply_to = ids[-1]
        elif parts or files:
            raise SendFailed("Telegram did not return the id needed to reply to this message.")

    if use_file or parts:
        suffix = {"md": ".md", "rich": ".md", "html": ".html", "none": ".txt"}[mode]
        with tempfile.TemporaryDirectory(prefix="tsend-") as directory:
            path = Path(directory) / ("message" + suffix)
            path.write_text(source, encoding="utf-8")
            sent = await send_files(
                [str(path)], "This message is too long, so it has been sent as a text file.",
                "none", True, reply_to,
            )
        ids = []
        record_sent(ids, sent)
        if files and not ids:
            raise SendFailed("Telegram did not return the id needed to reply to the text file.")
        if ids:
            reply_to = ids[-1]

    if files:
        await send_files(files, "", "none", force_document, reply_to)


async def telethon_send_files(
    client, receiver, files, caption, mode, force_document, reply_to,
    *, album, verbosity, sent_ids,
):
    async def send(group):
        async def op(peer):
            return await client.send_file(
                peer, group, caption=caption or None, parse_mode=None if mode == "none" else mode,
                reply_to=reply_to, allow_cache=False, force_document=force_document,
            )

        sent = await telethon_peer_op(client, receiver, op, "send file", verbosity=verbosity)
        record_sent(sent_ids, sent)
        return sent

    if album and len(files) > 1:
        return await send(files)
    return [await send(path) for path in files]


async def ptb_send_files(
    bot, chat_id, files, caption, mode, force_document, reply_to,
    *, album, verbosity, sent_ids,
):
    from telegram import InputFile, InputMediaDocument, InputMediaPhoto

    kwargs = dict(chat_id=chat_id, caption=caption or None, parse_mode=ptb_get_parse_mode(mode))
    if reply_to is not None:
        kwargs["reply_to_message_id"] = reply_to
    groups = {True: [], False: []}
    sent = []

    def load(path, *, attach=False):
        with open(path, "rb") as file:
            return InputFile(file, attach=attach)

    async def send_group(group, photo):
        if len(group) > 1 and album:
            media_type = InputMediaPhoto if photo else InputMediaDocument
            media = [media_type(media=load(path, attach=True)) for path in group]
            result = await ptb_retry(
                lambda: bot.send_media_group(media=media, **kwargs),
                what="send album", fatal_p=ptb_rejected_p, verbosity=verbosity,
            )
            record_sent(sent_ids, result)
            sent.extend(result)
        else:
            method = bot.send_photo if photo else bot.send_document
            argument = "photo" if photo else "document"
            for path in group:
                item = load(path)
                result = await ptb_retry(
                    lambda: method(**{argument: item}, **kwargs),
                    what="send file", fatal_p=ptb_rejected_p, verbosity=verbosity,
                )
                record_sent(sent_ids, result)
                sent.append(result)
        group.clear()

    for path in files:
        photo = not force_document and Path(path).suffix.lower() in (".jpg", ".jpeg", ".png")
        group = groups[photo]
        group.append(path)
        if not album or len(group) == 10:
            await send_group(group, photo)
    for photo, group in groups.items():
        if group:
            await send_group(group, photo)
    return sent


def ptb_get_parse_mode(mode_str):
    if mode_str:
        mode_str = mode_str.lower()

    from telegram.constants import ParseMode

    parse_modes = {
        "markdown": ParseMode.MARKDOWN,
        "html": ParseMode.HTML,
        "none": None,
    }

    return parse_modes.get(mode_str, parse_modes["markdown"])


async def ptb_send_poll(bot, poll_arguments, max_retries=20, verbosity=2):
    api_kwargs = {}
    if poll_arguments["allow_adding_options"]:
        api_kwargs["allow_adding_options"] = True

    for attempt in range(max_retries):
        try:
            await bot.send_poll(
                chat_id=poll_arguments["chat_id"],
                question=poll_arguments["question"],
                options=poll_arguments["bot_api_options"],
                is_anonymous=poll_arguments["is_anonymous"],
                type=poll_arguments["poll_type"],
                allows_multiple_answers=poll_arguments["allow_multiple"],
                correct_option_id=poll_arguments["correct_index"],
                explanation=poll_arguments["explanation"],
                open_period=poll_arguments["open_period"],
                close_date=poll_arguments["close_date_ts"],
                disable_notification=poll_arguments["disable_notification"],
                api_kwargs=api_kwargs or None,
            )
            break
        except Exception as e:
            await handle(e, attempt, max_retries, verbosity)


async def telethon_send_poll(client, poll_arguments, max_retries=30, verbosity=1):
    from telethon.tl import functions, types

    def _twe(text):
        return types.TextWithEntities(text=str(text), entities=[])

    answers = []
    for idx, option in enumerate(poll_arguments["options"]):
        option_bytes = idx.to_bytes(2, byteorder="big")
        media = option.get("media")
        text = _poll_option_text(option)
        text_entities = []
        answer_kwargs = {}
        if media:
            media_type = str(media.get("type") or "").strip().lower()
            if media_type == "link" and media.get("text_url_entity"):
                text_entities.append(
                    types.MessageEntityTextUrl(
                        offset=0,
                        length=_utf16_len(text),
                        url=str(media.get("url") or ""),
                    )
                )
            else:
                answer_kwargs["media"] = await _telethon_message_media_from_bot_media(
                    client,
                    poll_arguments["chat_id"],
                    media,
                    types,
                    functions,
                )
        answers.append(
            types.PollAnswer(
                text=types.TextWithEntities(text=str(text), entities=text_entities),
                option=option_bytes,
                **answer_kwargs,
            )
        )

    poll = types.Poll(
        id=0,
        question=_twe(poll_arguments["question"]),
        answers=answers,
        hash=0,
        public_voters=not poll_arguments["is_anonymous"],
        multiple_choice=poll_arguments["allow_multiple"],
        quiz=(poll_arguments["poll_type"] == "quiz"),
        open_answers=poll_arguments["allow_adding_options"] or None,
        close_period=poll_arguments["open_period"],
        close_date=poll_arguments["close_date_dt"],
    )

    correct_answers = None
    if poll_arguments["poll_type"] == "quiz":
        correct_answers = [
            answers[poll_arguments["correct_index"]].option,
        ]

    input_media = types.InputMediaPoll(
        poll=poll,
        correct_answers=correct_answers,
        solution=poll_arguments["explanation"],
    )

    for attempt in range(max_retries):
        try:
            await client.send_message(
                poll_arguments["chat_id"],
                message=None,
                file=input_media,
                silent=poll_arguments["disable_notification"],
            )
            break
        except Exception as e:
            await handle(e, attempt, max_retries, verbosity)


def _bot_api_chat_id_from_telethon_entity(entity):
    from telethon.tl import types

    if isinstance(entity, types.User):
        return entity.id
    if isinstance(entity, types.Chat):
        return -entity.id
    if isinstance(entity, types.Channel):
        return int(f"-100{entity.id}")
    entity_id = getattr(entity, "id", None)
    if entity_id is None:
        raise SystemExit(f"Could not convert Telegram entity to Bot API chat_id: {entity!r}")
    return entity_id


async def _ptb_bot_from_env():
    import telegram
    from telegram.ext import ApplicationBuilder

    proxy_url = os.environ.get("HTTP_PROXY")
    if proxy_url:
        app = (
            ApplicationBuilder()
            .token(token)
            .proxy(proxy_url)
            .get_updates_proxy(proxy_url)
            .build()
        )
        return app.bot
    return telegram.Bot(token)


async def ptb_send_poll_from_telethon_resolution(client, poll_arguments, receiver, verbosity):
    if not token:
        raise SystemExit(
            "Rich poll option media requires the Bot API backend, but TSEND_TOKEN/TELEGRAM_TOKEN is not set."
        )

    entity = await client.get_entity(receiver)
    bot_api_chat_id = _bot_api_chat_id_from_telethon_entity(entity)
    poll_arguments = dict(poll_arguments)
    poll_arguments["chat_id"] = bot_api_chat_id

    bot = await _ptb_bot_from_env()
    async with bot:
        await ptb_send_poll(bot, poll_arguments, verbosity=verbosity)


def parse_message_ids(raw):
    if raw is None:
        raw = []
    elif not isinstance(raw, (list, tuple)):
        #: docopt makes `<message_id>` a list only in the pattern that repeats it.
        raw = [raw]
    try:
        ids = [int(i) for i in raw]
    except ValueError:
        raise SystemExit(f"Message ids must be integers: {raw!r}")
    if not ids:
        raise SystemExit("No message ids given.")
    return ids


def edit_text_check(message):
    message = str(message or "").strip()
    if not message:
        raise SystemExit("Cannot edit a message to empty text.")
    if len(message) > 4096:
        raise SystemExit("Edited text exceeds Telegram's 4096-character limit.")
    return message


RICH_PARSE_MODE = "rich"
RICH_MESSAGE_MAX_CHARS = 32768


def parse_mode_rich_p(parse_mode_str):
    return str(parse_mode_str or "").strip().lower() == RICH_PARSE_MODE


CLASSIC_MESSAGE_MAX_CHARS = 4000
RICH_MESSAGE_MAX_BLOCKS = 500

_FENCE = re.compile(r"^[ \t]*(?P<mark>`{3,}|~{3,})[^\n]*", re.M)
_MATH = re.compile(r"^[ \t]*\$\$(?:[^\n]*?\$\$[ \t]*$|[ \t]*$)", re.M)
_TABLE_CELL_RULE = re.compile(r"[ \t]*:?-+:?[ \t]*")
_LIST_ITEM = re.compile(r"(?P<indent>[ \t]*)(?:[-+*]|\d+[.)])[ \t]+\S")
_HTML_TOKEN = re.compile(
    r"</?(?P<tag>[a-zA-Z][\w-]*)(?:\s+(?:[^>'\"]|'[^']*'|\"[^\"]*\")*)?\s*/?>"
    r"|&(?:#[xX][0-9a-fA-F]+|#\d+|[a-zA-Z][\w]*);"
)
_MD_LINK = r"!?\[(?P<label>(?:[^\[\]\\]|\\.)*)\]\((?:[^()\\]|\\.|\([^()]*\))*\)"
_MD_INLINE = re.compile(
    rf"{_MD_LINK}|(?<!`)(?P<code_mark>`+)(?P<code_body>[^`]+)(?P=code_mark)(?!`)"
    r"|(?P<mark>\*{1,3}|_{1,3}|~~|==|\|\|)"
    r"(?P<body>(?!\s)(?:\\.|[^\\])+?)(?<!\s)(?P=mark)|\\[^\w\s]"
)
_HTML_VOID = frozenset(("br", "hr", "img", "input", "link", "meta", "source", "wbr"))


class _SplitRegion(NamedTuple):
    start: int
    body_start: int
    body_end: int
    end: int
    reopen: str = ""
    close: str = ""


def _message_structure(text, mode, bot_api):
    """Find protected spans, rendered character removals and estimated block starts."""
    regions = []
    hidden = []
    blocks = []
    opaque_until = 0
    lines = text.splitlines(keepends=True)
    offsets = list(accumulate(map(len, lines), initial=0))
    paragraph = False
    table_until = -1
    for i, line in enumerate(lines):
        start, end = offsets[i:i + 2]
        if start < opaque_until:
            continue
        fence = _FENCE.match(line)
        math = _MATH.match(line)
        if fence and fence["mark"] in line[fence.end("mark"):]:
            fence = None
        if fence or math:
            mark = fence["mark"] if fence else "$$"
            if math and math[0].strip() != mark:
                regions.append(_SplitRegion(start, end, end, end))
                opaque_until = end
                blocks.append(start)
                paragraph = False
                continue
            extra = mark[0] + "*" if fence else ""
            closer = re.compile(rf"^[ \t]*{re.escape(mark)}{extra}[ \t]*\r?$", re.M)
            if closing := closer.search(text, end):
                body_end, opaque_until = closing.start(), closing.end()
                if text[opaque_until:opaque_until + 1] == "\n":
                    opaque_until += 1
            else:
                body_end = opaque_until = len(text)
            regions.append(_SplitRegion(start, end, body_end, opaque_until, line, "\n" + mark))
            if mode == "md" and mark == "```" and closing:
                if bot_api:
                    hidden.extend(((start, end), (body_end, closing.end())))
                else:
                    mark_start = start + fence.start("mark")
                    closing_start = closing.start() + len(closing[0]) - len(closing[0].lstrip(" \t"))
                    hidden.extend(((mark_start, mark_start + 3), (closing_start, closing_start + 3)))
            blocks.append(start)
            paragraph = False
            continue
        if (
            i > table_until and i + 1 < len(lines) and "|" in line
            and all(_TABLE_CELL_RULE.fullmatch(cell) for cell in lines[i + 1].strip().strip("|").split("|"))
        ):
            table_until = i + 1
            while table_until + 1 < len(lines) and "|" in lines[table_until + 1]:
                table_until += 1
            header = text[start:offsets[i + 2]]
            regions.append(_SplitRegion(start, offsets[i + 2], offsets[table_until + 1], offsets[table_until + 1], header))
            blocks.append(start)
        item = _LIST_ITEM.match(line)
        if item:
            indent = len(item["indent"])
            last = i + 1
            while last < len(lines):
                following = lines[last]
                if not following.strip() and last + 1 < len(lines):
                    following = lines[last + 1]
                if not following.strip() or len(following) - len(following.lstrip(" \t")) <= indent:
                    break
                last += 1
            end_of_item = offsets[last]
            regions.append(_SplitRegion(start, start + item.end() - 1, end_of_item, end_of_item))
        structural = (
            i <= table_until or item is not None
            or re.match(r"\s*(?:#{1,6}\s|>|</?(?:details|summary)\b)", line)
        )
        if line.strip() and (structural or not paragraph):
            blocks.append(start)
        paragraph = bool(line.strip() and not structural)

    literal_regions = [
        r for r in regions if r.close or (r.body_start == r.end and r.body_end == r.end)
    ]
    literal_starts = [r.start for r in literal_regions]

    def in_literal(pos):
        index = bisect_right(literal_starts, pos) - 1
        return index >= 0 and pos < literal_regions[index].end

    tags = []
    if mode in ("html", "rich") or "<details" in text.lower():
        for match in _HTML_TOKEN.finditer(text):
            start, end = match.span()
            if mode != "html" and in_literal(start):
                continue
            tag = match["tag"]
            if tag is None:
                regions.append(_SplitRegion(start, end, end, end))
                if mode == "html":
                    hidden.append((start + len(unescape(match[0])), end))
                continue
            tag = tag.lower()
            if mode == "html":
                hidden.append((start, end))
            regions.append(_SplitRegion(start, end, end, end))
            if tag in _HTML_VOID or match[0].endswith("/>"):
                continue
            if match[0].startswith("</"):
                if tags and tags[-1][0] == tag:
                    _, opening = tags.pop()
                    if mode in ("html", "rich") or tag in ("details", "summary"):
                        reopen = opening[0]
                        close = match[0]
                        if tag == "details" and mode != "html":
                            reopen += "\n"
                            close = "\n" + close
                        regions.append(_SplitRegion(opening.start(), opening.end(), start, end, reopen, close))
            else:
                tags.append((tag, match))

    def markdown_regions(first, last):
        for match in _MD_INLINE.finditer(text, first, last):
            start, end = match.span()
            if match["label"] is not None:
                group = "label"
            elif match["code_body"] is not None:
                group = "code_body"
            else:
                group = "body"
            body_start, body_end = match.span(group)
            if body_start < 0:
                regions.append(_SplitRegion(start, end, end, end))
                if mode == "md" and bot_api and match[0][1] in "_*`[":
                    hidden.append((start, start + 1))
                continue
            mark = match["mark"] or match["code_mark"]
            if mode == "md" and group == "label" and match[0].startswith("!"):
                start += 1
            regions.append(_SplitRegion(start, body_start, body_end, end, text[start:body_start], text[body_end:end]))
            delimiters = ("*", "_", "`") if bot_api else ("**", "__", "~~", "`")
            if mode == "md" and (group == "label" or mark in delimiters):
                hidden.extend(((start, body_start), (body_end, end)))
            if (mode == "rich" or (mode == "md" and not bot_api)) and group != "code_body":
                markdown_regions(body_start, body_end)

    if mode in ("md", "rich"):
        first = 0
        for region in literal_regions:
            markdown_regions(first, region.start)
            first = region.end
        markdown_regions(first, len(text))
    return regions, hidden, blocks


def _split_points(text, regions):
    starts = sorted(regions, key=lambda r: (r.start, -r.end))
    pending = iter(starts)
    region = next(pending, None)
    active = []
    for pos in range(1, len(text)):
        active = [r for r in active if r.end > pos]
        while region is not None and region.start < pos:
            if region.end > pos:
                active.append(region)
            region = next(pending, None)
        if any(not (r.body_start < pos < r.body_end) for r in active):
            continue
        previous = text[pos - 1]
        if previous == "\n":
            priority = 0 if not text[text.rfind("\n", 0, pos - 1) + 1:pos - 1].strip() else 1
        else:
            priority = 2 if previous.isspace() else 3
        if active:
            priority += 4
        opening = "".join(r.reopen for r in active)
        closing = "".join(r.close for r in reversed(active))
        if previous == "\n" and closing.startswith("\n"):
            closing = closing[1:]
        yield pos, priority, opening, closing


def _split_metrics(text, mode, bot_api):
    regions, hidden, blocks = _message_structure(text, mode, bot_api)
    sizes = [1] * len(text)
    for start, end in hidden:
        sizes[start:end] = [0] * (end - start)
    return regions, list(accumulate(sizes, initial=0)), sorted(blocks)


def split_message(
    text, mode, *, bot_api=False, char_limit=None,
    block_limit=RICH_MESSAGE_MAX_BLOCKS, bisect=False,
):
    """Return standalone source parts, or None if markup leaves no usable cut."""
    rich = mode == "rich"
    if char_limit is None:
        char_limit = RICH_MESSAGE_MAX_CHARS if rich else CLASSIC_MESSAGE_MAX_CHARS
    regions, sizes, blocks = _split_metrics(text, mode, bot_api)
    if not bisect and sizes[-1] <= char_limit and (not rich or len(blocks) <= block_limit):
        return [text] if text.strip() else []

    def wrapper_size(wrapper):
        if mode == "html":
            return len(_HTML_TOKEN.sub("", wrapper))
        if mode == "md":
            return len(wrapper) if "\n" in wrapper else 0
        return len(wrapper)

    cuts = list(_split_points(text, regions))
    parts = []
    start = 0
    opening = ""
    cursor = 0
    first_text = len(text) - len(text.lstrip())
    last_text = len(text.rstrip())
    while start < len(text):
        budget = sizes[start] + char_limit - wrapper_size(opening)
        end = bisect_right(sizes, budget) - 1
        if rich:
            first_block = bisect_left(blocks, start)
            at_block_start = first_block < len(blocks) and blocks[first_block] == start
            overhead_blocks = max(not at_block_start, len(opening.splitlines()))
            available = block_limit - overhead_blocks
            if available < 0:
                return None
            if first_block + available < len(blocks):
                end = min(end, blocks[first_block + available])
        if end == len(text) and not bisect:
            parts.append(opening + text[start:])
            break
        best = None
        best_score = None
        midpoint = sizes[-1] // 2
        for index in range(cursor, len(cuts)):
            pos, priority, next_opening, closing = cuts[index]
            if pos > end:
                break
            if sizes[pos] + wrapper_size(closing) > budget:
                continue
            if bisect and (
                not first_text < pos < last_text
                or sizes[-1] - sizes[pos] + len(next_opening) > char_limit
            ):
                continue
            score = (priority, abs(sizes[pos] - midpoint) if bisect else -pos)
            if best_score is None or score < best_score:
                best, best_score = index, score
        if best is None:
            return None
        pos, _, next_opening, closing = cuts[best]
        body = text[start:pos]
        if mode in ("md", "rich") and closing.startswith(("*", "_", "~~", "==", "||")):
            body = body.rstrip()
        parts.append(opening + body + closing)
        if bisect:
            return [parts[0], next_opening + text[pos:]]
        start, opening, cursor = pos, next_opening, best + 1
    return [part for part in parts if part.strip()]


def max_parts_check(value):
    if value is None:
        value = getenv("TSEND_MAX_PARTS", "3")
    try:
        limit = int(value)
        if limit >= 0:
            return limit
    except ValueError:
        pass
    raise SystemExit("--max-parts (or TSEND_MAX_PARTS) must be a non-negative integer.")


def rich_markdown_check(markdown, *, editing=False):
    """Trim outer blank lines and check the one-message limit for edits."""
    #: Only blank lines are trimmed from the start: stripping all leading
    #: whitespace would turn an indented code block into a paragraph.
    markdown = re.sub(r"\A(?:[ \t]*\n)+", "", str(markdown or "")).rstrip()
    if not markdown:
        raise SystemExit("A rich message cannot be empty.")
    if editing and len(markdown) > RICH_MESSAGE_MAX_CHARS:
        raise SystemExit(
            f"Rich message is too long: {len(markdown)}/{RICH_MESSAGE_MAX_CHARS} characters. "
            "An edit replaces just one message."
        )
    return markdown


#: Errors about the message rather than the peer: re-resolving the peer cannot help,
#: and neither can retrying (e.g. editing a message that was already deleted).
MESSAGE_PERMANENT_ERRORS = (
    "MessageIdInvalidError",
    "MessageDeleteForbiddenError",
    "MessageAuthorRequiredError",
    "MessageEditTimeExpiredError",
)


async def telethon_peer_op(
    client, receiver, op, what, max_retries=5, verbosity=1, *, fatal_p=None
):
    """Runs `op(peer)`, re-resolving a stale peer once and retrying transient errors,
    then retrying with the refreshed peer. `fatal_p(err)`, when given, picks further
    errors that fail at once instead of being retried."""
    refreshed = False
    attempt = 0
    while attempt < max_retries:
        try:
            return await op(receiver)
        except SendFailed:
            raise
        except Exception as err:
            if is_permanent_error(err) and not refreshed:
                refreshed = True
                entity = await refresh_entity(client, receiver, verbosity)
                if entity is not None:
                    receiver = entity
                    continue

            if (
                is_permanent_error(err)
                or type(err).__name__ in MESSAGE_PERMANENT_ERRORS
                or (fatal_p is not None and fatal_p(err))
            ):
                raise SendFailed(f"Cannot {what}: {type(err).__name__}: {err}") from err

            await handle(err, attempt, max_retries, verbosity)
            attempt += 1

    raise SendFailed(f"Failed to {what} after {max_retries} attempts.")


async def telethon_delete(client, receiver, message_ids, verbosity=1):
    async def op(peer):
        affected = await client.delete_messages(peer, message_ids, revoke=True)
        #: One AffectedMessages per chunk of ids; its pts_count is how many were
        #: actually deleted. Telegram answers a message it will not delete (too old
        #: for a bot, already gone) by deleting nothing, not with an error.
        deleted = sum(getattr(a, "pts_count", 0) for a in (affected or []))
        if verbosity >= 2:
            print(f"Deleted {deleted} of {len(message_ids)} message(s).", file=sys.stderr)
        if deleted < len(message_ids):
            raise SendFailed(
                f"Deleted only {deleted} of {len(message_ids)} message(s) in {receiver}."
            )
        return deleted

    return await telethon_peer_op(
        client, receiver, op, f"delete from {receiver}", verbosity=verbosity
    )


async def telethon_edit(
    client,
    receiver,
    message_id,
    message,
    parse_mode=None,
    verbosity=1,
    *,
    rich_message=None,
):
    """Replaces the text of `message_id`; with `rich_message` (see
    telethon_rich_message), replaces it with that rich message instead."""
    from telethon.errors import MessageNotModifiedError
    from telethon.tl import functions

    async def op(peer):
        try:
            if rich_message is not None:
                #: edit_message takes no rich_message, so this is the raw request.
                return await client(
                    functions.messages.EditMessageRequest(
                        peer=peer,
                        id=message_id,
                        message="",
                        rich_message=rich_message,
                        no_webpage=True,
                    )
                )
            return await client.edit_message(
                peer, message_id, message, parse_mode=parse_mode, link_preview=False
            )
        except MessageNotModifiedError:
            #: Already showing this text, which is what the caller wanted.
            return None

    return await telethon_peer_op(
        client,
        receiver,
        op,
        f"edit {message_id} in {receiver}",
        verbosity=verbosity,
        fatal_p=(telethon_rejected_p if rich_message is not None else None),
    )


def telethon_rich_message(markdown, *, tl_types=None):
    """Builds the InputRichMessageMarkdown for `markdown`, or exits naming the fix
    when this Telethon predates rich messages. Call it before connecting, so that
    case fails fast."""
    if tl_types is None:
        from telethon.tl import types as tl_types

    rich_class = getattr(tl_types, "InputRichMessageMarkdown", None)
    if rich_class is None:
        import telethon
        from telethon.tl.alltlobjects import LAYER

        #: Rich messages arrived in layer 227, which Telethon 1.44.0 was the first
        #: to ship. Probing the class rather than the version also covers a
        #: patched or regenerated Telethon.
        raise SystemExit(
            f"--parse-mode=rich needs Telethon 1.44 or newer (layer 227+), but "
            f"{sys.executable} has Telethon {telethon.__version__} (layer {LAYER}). "
            "Run tsend with a Python whose Telethon is new enough, or use the "
            "Bot API backend instead: TSEND_BACKEND=2."
        )
    return rich_class(markdown=markdown)


def telethon_sent_message_id(result, *, random_id):
    """The id of the message a raw SendMessageRequest created, or None.

    Telegram may answer with an UpdateShortSentMessage, which carries nothing but
    the id; otherwise the Updates pair our random_id with it."""
    from telethon.tl import types

    if isinstance(result, types.UpdateShortSentMessage):
        return result.id
    updates = getattr(result, "updates", None) or []
    for update in updates:
        if isinstance(update, types.UpdateMessageID) and update.random_id == random_id:
            return update.id
    for update in updates:
        if isinstance(update, (types.UpdateNewMessage, types.UpdateNewChannelMessage)):
            return update.message.id
    return None


def telethon_rejected_p(err):
    """True when Telegram refused the request itself (malformed or oversized
    content, a missing right, no Premium), which no retry can fix."""
    from telethon.errors import BadRequestError, ForbiddenError

    return isinstance(err, (BadRequestError, ForbiddenError))


async def telethon_send_rich(
    client, receiver, *, rich_message, link_preview=False, verbosity=1, sent_ids=None, reply_to=None
):
    """Sends one rich message (see telethon_rich_message) and returns its id."""
    from telethon.tl import functions, types

    async def op(peer):
        #: send_message takes no rich_message, so this is the raw request, which
        #: needs the empty text alongside it.
        request = functions.messages.SendMessageRequest(
            peer=peer,
            message="",
            rich_message=rich_message,
            no_webpage=not link_preview,
            reply_to=types.InputReplyToMessage(reply_to) if reply_to is not None else None,
        )
        result = await client(request)
        message_id = telethon_sent_message_id(result, random_id=request.random_id)
        if verbosity >= 2:
            print(
                f"Sent rich message {message_id}; Telegram answered with "
                f"{type(result).__name__}.",
                file=sys.stderr,
            )
        if message_id is None:
            print(
                "tsend: sent, but Telegram's answer "
                f"({type(result).__name__}) did not say the new message's id.",
                file=sys.stderr,
            )
        return message_id

    try:
        message_id = await telethon_peer_op(
            client,
            receiver,
            op,
            f"send a rich message to {receiver}",
            verbosity=verbosity,
            fatal_p=telethon_rejected_p,
        )
    except SendFailed as error:
        if rich_block_limit(error.__cause__):
            raise RichBlockLimit(str(error)) from error
        raise
    record_sent(sent_ids, message_id)
    return message_id


def ptb_error_is(e, fragment):
    return fragment.lower() in str(e).lower()


def ptb_rejected_p(e):
    """True when the Bot API refused the request itself (bad arguments, a missing
    right, a method this server lacks), which no retry can fix."""
    from telegram.error import BadRequest, EndPointNotFound, Forbidden, InvalidToken

    return isinstance(e, (BadRequest, EndPointNotFound, Forbidden, InvalidToken))


async def ptb_retry(call, *, what, fatal_p, max_retries=5, verbosity=1):
    """Awaits `call()`, retrying transient errors; those `fatal_p` picks fail at once."""
    for attempt in range(max_retries):
        try:
            return await call()
        except Exception as e:
            if fatal_p(e):
                raise SendFailed(f"Cannot {what}: {e}") from e
            await handle(e, attempt, max_retries, verbosity)
    raise SendFailed(f"Failed to {what} after {max_retries} attempts.")


def ptb_rich_message(markdown):
    """The Bot API's InputRichMessage for `markdown`."""
    return dict(markdown=markdown)


async def ptb_delete(bot, chat_id, message_ids, max_retries=5, verbosity=1):
    async def call():
        #: deleteMessages returns True even when it skipped ids it could not
        #: find, so a single id goes through deleteMessage, which does fail.
        if len(message_ids) == 1:
            return await bot.delete_message(chat_id=chat_id, message_id=message_ids[0])
        return await bot.delete_messages(chat_id=chat_id, message_ids=message_ids)

    return await ptb_retry(
        call,
        what=f"delete from {chat_id}",
        fatal_p=lambda e: ptb_error_is(e, "message to delete not found")
        or ptb_error_is(e, "message can't be deleted"),
        max_retries=max_retries,
        verbosity=verbosity,
    )


async def ptb_edit(
    bot,
    chat_id,
    message_id,
    message,
    parse_mode=None,
    max_retries=5,
    verbosity=1,
    *,
    rich_markdown=None,
):
    """Replaces the text of `message_id`; with `rich_markdown`, replaces it with
    that rich message instead."""

    async def call():
        try:
            if rich_markdown is not None:
                #: editMessageText takes rich_message in place of text (Bot API
                #: 10.1). PTB 20.8 predates it, and api_kwargs passes it through.
                return await bot.edit_message_text(
                    text=None,
                    chat_id=chat_id,
                    message_id=message_id,
                    api_kwargs=dict(rich_message=ptb_rich_message(rich_markdown)),
                )
            return await bot.edit_message_text(
                text=message,
                chat_id=chat_id,
                message_id=message_id,
                parse_mode=parse_mode,
            )
        except Exception as e:
            if ptb_error_is(e, "message is not modified"):
                return None
            raise

    def fatal_p(e):
        if rich_markdown is not None and ptb_rejected_p(e):
            return True
        return ptb_error_is(e, "message to edit not found") or ptb_error_is(
            e, "message can't be edited"
        )

    return await ptb_retry(
        call,
        what=f"edit {message_id} in {chat_id}",
        fatal_p=fatal_p,
        max_retries=max_retries,
        verbosity=verbosity,
    )


async def ptb_send_rich(
    bot,
    chat_id,
    *,
    markdown,
    link_preview=False,
    max_retries=5,
    verbosity=1,
    sent_ids=None,
    reply_to=None,
):
    """Sends one rich message through the Bot API's sendRichMessage and returns its id."""
    api_kwargs = dict(chat_id=chat_id, rich_message=ptb_rich_message(markdown))
    if reply_to is not None:
        api_kwargs["reply_parameters"] = dict(message_id=reply_to)
    if not link_preview:
        api_kwargs["link_preview_options"] = dict(is_disabled=True)

    async def call():
        #: PTB 20.8 predates sendRichMessage (Bot API 10.1), so this goes through
        #: its generic do_api_request, which answers with the raw Message dict.
        return await bot.do_api_request("sendRichMessage", api_kwargs=api_kwargs)

    try:
        sent = await ptb_retry(
            call,
            what=f"send a rich message to {chat_id}",
            fatal_p=ptb_rejected_p,
            max_retries=max_retries,
            verbosity=verbosity,
        )
    except SendFailed as error:
        if rich_block_limit(error.__cause__):
            raise RichBlockLimit(str(error)) from error
        raise
    message_id = sent.get("message_id") if isinstance(sent, dict) else None
    if verbosity >= 2 and isinstance(sent, dict):
        #: The only way to see what the server made of the Markdown: a rich
        #: message never gives its source back.
        blocks = (sent.get("rich_message") or {}).get("blocks") or []
        kinds = ", ".join(str(b.get("type")) for b in blocks if isinstance(b, dict))
        print(
            f"Sent rich message {message_id}; Telegram parsed it into: {kinds or '?'}.",
            file=sys.stderr,
        )
    record_sent(sent_ids, message_id)
    return message_id


async def send_with_ptb(bot, receiver, message, mode, arguments, max_parts, verbosity, sent_ids):
    source = arguments["<message>"]
    files = arguments["--file"].copy()
    if mode == "html":
        sanitized = sanitize_telegram_html(message)
        message = sanitized["html"]
        files.extend(sanitized["image_files"])

    async def send_part(part, reply_to):
        if mode == "rich":
            return await ptb_send_rich(
                bot, receiver, markdown=part, reply_to=reply_to,
                link_preview=arguments["--link-preview"], verbosity=verbosity,
            )
        kwargs = dict(chat_id=receiver, text=part, parse_mode=ptb_get_parse_mode(mode))
        if reply_to is not None:
            kwargs["reply_to_message_id"] = reply_to
        return await ptb_retry(
            lambda: bot.send_message(**kwargs), what=f"send a message to {receiver}",
            fatal_p=ptb_rejected_p, verbosity=verbosity,
        )

    async def send_files(paths, caption, caption_mode, force_document, reply_to):
        return await ptb_send_files(
            bot, receiver, paths, caption, caption_mode, force_document, reply_to,
            album=not arguments["--no-album"], verbosity=verbosity, sent_ids=sent_ids,
        )

    await send_sequence(
        message, mode, send_part=send_part, send_files=send_files, files=files,
        force_document=arguments["--force-document"], max_parts=max_parts,
        sent_ids=sent_ids, bot_api=True, source=source,
    )


async def send_with_telethon(client, receiver, message, mode, arguments, max_parts, verbosity, sent_ids, *, premium):
    source = arguments["<message>"]
    if mode == "html":
        message = re.sub(r"(<(?:br|p)\s*/?>)", r"\1\n", message)

    async def send_part(part, reply_to):
        if mode == "rich":
            return await telethon_send_rich(
                client, receiver, rich_message=telethon_rich_message(part), reply_to=reply_to,
                link_preview=arguments["--link-preview"], verbosity=verbosity,
            )

        async def op(peer):
            return await client.send_message(
                peer, part, parse_mode=None if mode == "none" else mode,
                link_preview=arguments["--link-preview"], reply_to=reply_to,
            )

        return await telethon_peer_op(client, receiver, op, "send message", verbosity=verbosity)

    async def send_files(paths, caption, caption_mode, force_document, reply_to):
        return await telethon_send_files(
            client, receiver, paths, caption, caption_mode, force_document, reply_to,
            album=not arguments["--no-album"], verbosity=verbosity, sent_ids=sent_ids,
        )

    await send_sequence(
        message, mode, send_part=send_part, send_files=send_files, files=arguments["--file"],
        force_document=arguments["--force-document"], max_parts=max_parts,
        sent_ids=sent_ids, caption_limit=4096 if premium else 1024, source=source,
    )


async def tsend(arguments):
    poll_mode = bool(arguments.get("poll"))
    delete_mode = bool(arguments.get("delete"))
    edit_mode = bool(arguments.get("edit"))
    poll_arguments = parse_poll_arguments(arguments) if poll_mode else None
    verbosity = _parse_verbosity(arguments)

    arguments["<receiver>"] = normalize_destination(arguments.get("<receiver>"))

    message_ids = None
    if delete_mode or edit_mode:
        message_ids = parse_message_ids(arguments.get("<message_id>"))
        if edit_mode and len(message_ids) != 1:
            raise SystemExit("edit takes exactly one message id.")

    #: None unless asked for, so the send paths skip the bookkeeping.
    sent_ids = [] if arguments.get("--print-ids") else None

    parse_mode_str = (arguments.get("--parse-mode") or "md").strip().lower()
    if parse_mode_str == "markdown":
        parse_mode_str = "md"
    rich_p = parse_mode_rich_p(parse_mode_str)
    receiver = p2int(arguments["<receiver>"])
    message = None
    max_parts = None
    if edit_mode:
        if rich_p:
            message = rich_markdown_check(arguments["<message>"], editing=True)
        else:
            message = edit_text_check(arguments["<message>"])
    elif not (poll_mode or delete_mode):
        if parse_mode_str not in ("md", "html", "none", "rich"):
            raise SystemExit(f"Unknown parse mode: {parse_mode_str}.")
        max_parts = max_parts_check(arguments.get("--max-parts"))
        message = str(arguments["<message>"])
        message = rich_markdown_check(message) if rich_p else message.strip()

    telethon_rich = None
    if rich_p and message is not None and backend != 2:
        telethon_rich = telethon_rich_message(message if edit_mode else "")

    lock_timeout = float(arguments.get("--lock-timeout") or 10)
    lock_path = arguments.get("--lock-path")
    lock_name = None
    lock = None
    if lock_path:
        if not lock_path.startswith("/"):
            lock_name = lock_path
            lock_path = None

        lock = await lock_acquire(
            lock_path=lock_path,
            lock_name=lock_name,
            timeout=60,
            verbose_p=False,
            force_after_timeout_p=True,
        )
        # ic(lock.lock_path)

    try:
        if backend == 2:
            # print("backend 2 used")
            bot = await _ptb_bot_from_env()

            async with bot:
                if poll_mode:
                    await ptb_send_poll(bot, poll_arguments, verbosity=verbosity)
                elif delete_mode:
                    await ptb_delete(
                        bot, p2int(arguments["<receiver>"]), message_ids, verbosity=verbosity
                    )
                elif edit_mode:
                    await ptb_edit(
                        bot,
                        p2int(arguments["<receiver>"]),
                        message_ids[0],
                        message,
                        parse_mode=ptb_get_parse_mode(parse_mode_str),
                        verbosity=verbosity,
                        rich_markdown=(message if rich_p else None),
                    )
                else:
                    await send_with_ptb(
                        bot, receiver, message, parse_mode_str, arguments,
                        max_parts, verbosity, sent_ids,
                    )
        else:  #: Telethon backend
            from telethon import TelegramClient

            # print("Telethon used")
            proxy = pysocks_proxy_from_env()

            client_params = dict(
                api_hash=api_hash,
                api_id=api_id,
                proxy=proxy,
            )
            #: Telethon appends `.session` when it is missing, so both forms of
            #: the path work. `expanduser` matters because callers pass
            #: shell-style paths that zsh never expanded.
            client_params["session"] = os.path.expanduser(
                session_path or "~/alice_is_happy"
            )
            client = TelegramClient(**client_params)

            await client.connect()
            me = await client.get_me()
            if me is None:
                #: Only log in when the session is not already authorized. This
                #: mirrors Telethon's own `start` (client/auth.py), minus its
                #: warning when an authorized user session is handed a bot
                #: token -- which we hit on every call, since TSEND_TOKEN is set
                #: globally while `tsend-main` uses a user session.
                if token:
                    # ic(token)
                    await client.start(bot_token=token)

                else:
                    await client.start()
                me = await client.get_me()

            try:
                if poll_mode:
                    me = await client.get_me()
                    if _poll_options_need_rich_bot_api(poll_arguments["options"]):
                        if verbosity >= 2:
                            print(
                                "Rich poll option media detected; using Bot API sendPoll "
                                f"after Telethon peer resolution (telethon_user_is_bot={bool(getattr(me, 'bot', False))})."
                            )
                        await ptb_send_poll_from_telethon_resolution(
                            client,
                            poll_arguments,
                            arguments["<receiver>"],
                            verbosity,
                        )
                    else:
                        await telethon_send_poll(client, poll_arguments, verbosity=verbosity)
                elif delete_mode:
                    await telethon_delete(
                        client, p2int(arguments["<receiver>"]), message_ids, verbosity=verbosity
                    )
                elif edit_mode:
                    await telethon_edit(
                        client,
                        p2int(arguments["<receiver>"]),
                        message_ids[0],
                        message,
                        #: "none" disables formatting, as for sends below.
                        parse_mode=(None if parse_mode_str == "none" else parse_mode_str),
                        verbosity=verbosity,
                        rich_message=telethon_rich,
                    )
                else:
                    await send_with_telethon(
                        client, receiver, message, parse_mode_str, arguments,
                        max_parts, verbosity, sent_ids,
                        premium=bool(getattr(me, "premium", False)),
                    )

            finally:
                #: Telethon returns None from disconnect() when it is already
                #: disconnected, and `await None` raises TypeError -- which used to
                #: bury the real error under a confusing traceback.
                disconnected = client.disconnect()
                if disconnected is not None:
                    await disconnected

    finally:
        if lock:
            await lock_release(
                lock_path=lock.lock_path,
                # check_pid_p=True,
                check_pid_p=False,
                verbose_p=False,
            )

        if sent_ids is not None:
            for message_id in sent_ids:
                print(message_id)


def parse_tsend(argv):
    return docopt(__doc__, version="telegram-send 0.1", argv=argv)


if __name__ == "__main__":
    argv = sys.argv[1:]
    arguments = parse_tsend(argv)

    # loop = asyncio.get_event_loop()
    loop = asyncio.new_event_loop()
    try:
        loop.run_until_complete(tsend(arguments))
    except SendFailed as e:
        #: Exit non-zero so callers can actually detect a failed send. This used to
        #: exit 0 no matter what, which is why a broken destination went unnoticed.
        print(f"tsend: {e}", file=sys.stderr)
        sys.exit(1)
