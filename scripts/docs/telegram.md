# Telegram helpers


## Destination safety

Zsh Telegram helpers that accept a `dest` argument, and the Python `tsend.py` receiver argument, abort before sending when the destination is empty or whitespace-only.

## Session selection

`tsend.py`'s Telethon backend (`TSEND_BACKEND=1`) reads its session file from
`TELEGRAM_SESSION`, falling back to `~/alice_is_happy` when that is unset. The
value is passed through `expanduser`, so a `~/...` path works even when the
shell never expanded it, and Telethon appends `.session` when the path does not
already end in it — both forms are accepted.

The Bot API backend (`TSEND_BACKEND=2`) has no session file at all; it is
stateless and authenticates per call with `TSEND_TOKEN`.

An already-authorized session is never re-logged-in, so `TSEND_TOKEN` being set
globally does not force a bot login onto a user session.

`tecast.py` honors the same variable and the same default.

## Sending as the main account

The default session is a bot. To send as the main user account instead, use the
`-main` variants, which inject `$telegram_session_main` into `TELEGRAM_SESSION`:

    tsend-main -- someUser 'hello'
    tsendf-main someUser ~/pics/cat.png
    air-main someUser

One variant exists per entry of `tsend_main_variants`: `tsend`, `tsend-retry`,
`tsendf`, `tsendf-discrete`, `tsendf-book`, `tsend-url`, `tsend-urls` and `air`.
They all go through `tlg-main-run`, so nested helpers inherit the session too.

`telegram_session_main` is host-specific and set outside this repository. When
it is unset the variants abort with an error naming the caller, rather than
silently falling back to the bot session.

## Long messages and attachments

All parse modes split long text into a chain of replies. Classic text (`md`,
`html`, `none`) uses 4000 characters per message after formatting. Rich text
uses up to 32768 characters and an estimate of 500 blocks. The splitter
prefers paragraph breaks, then line breaks and spaces. It keeps tables, lists,
math, and `<details>` together when they fit and reopens long code fences in
each part. If Telegram rejects a rich part for having too many blocks, tsend
tries again with smaller parts.

`--max-parts N` controls when tsend uploads the complete text as one file with
a short caption. The default is three parts. Set `TSEND_MAX_PARTS` to change
that default, or pass `--max-parts 0` to disable the cap. The fallback is
`message.md` for Markdown and rich text, `message.html` for HTML, or
`message.txt` for plain text.

    tsend --max-parts=0 --parse-mode=md --print-ids -- someUser "$(< notes.md)"
    tsend --parse-mode=rich --file=chart.png -- someUser "$(< notes.md)"

With `--file`, classic text that fits the caption stays on the attachment.
The caption limit is 1024 characters, or 4096 for a Premium Telethon account.
Longer text and rich text are sent first, and the files reply to the last
part. `--print-ids` writes one id per message, including uploaded files.

## Rich messages

A **rich message** is the message kind Telegram added in Bot API 10.1 (MTProto
layer 227), whose Markdown the server parses itself: headings, tables with
alignment, task lists, LaTeX, footnotes and `<details>`.

`--parse-mode=rich` selects it, for sends and for the `edit` command:

    tsend --parse-mode=rich -- someUser "$(< notes.md)"
    tsend edit --parse-mode=rich -- someUser 42 "$(< notes.md)"

[agfi:md2tlg2] and [agfi:org2tlg2] are the rich versions of [agfi:md2tlg] and
[agfi:org2tlg], which stay classic.

### The two backends

- **Telethon** (`TSEND_BACKEND=1`) sends a raw `messages.sendMessage` with an
  empty text plus `InputRichMessageMarkdown`, and edits with a raw
  `messages.editMessage`, because Telethon's `send_message` and `edit_message`
  take no rich message. This needs **Telethon 1.44 or newer**. On an older one,
  tsend exits 1 before connecting, naming
  the Python and its Telethon version and the two ways out: run under a newer
  Telethon, or use the Bot API backend. tsend's shebang is `/usr/bin/env
  python`, so putting another environment's `bin` first in `PATH` is enough to
  switch.
- **Bot API** (`TSEND_BACKEND=2`) calls `sendRichMessage`, and `editMessageText`
  with `rich_message` in place of `text`. python-telegram-bot 20.8 predates
  both, so tsend reaches them through its generic `do_api_request` and its
  `api_kwargs`; no upgrade is needed.

### Rules

- **Failures.** Network errors are retried. Rejections such as invalid Markdown,
  a missing right, or no Premium surface the server's error immediately.
- **Accounts.** Bots can send rich messages as they are. User accounts, such as
  the `-main` variants, need Premium.
- **Link previews** are off unless `--link-preview` is given, on both backends.
- **Edits** take the whole new Markdown. Telegram never gives a rich message's
  source back. An edit replaces one message and is subject to that message's limits.
- **Debugging.** With `-v`, a send says what Telegram answered. The Bot API
  backend also lists the blocks the server parsed the Markdown into, which is
  the only view of that there is.

### `md2tlg2` and `org2tlg2`

[agfi:md2tlg2] is [agfi:md2tlg] with the rich mode; it also sends to
`$me_tlg`, and it takes extra tsend arguments from `tsend_opts`.

[agfi:org2tlg2] converts org to GitHub-flavored Markdown (pandoc's
`gfm-tex_math_gfm`) rather than the pandoc Markdown of [agfi:org2md]. GitHub's
dialect is what Telegram's rich parser reads: pipe tables instead of
space-aligned ones, and `$...$` math instead of GitHub's own dollar-backtick
form. Unlike [agfi:org2tlg], it unescapes nothing afterwards; those `sd`
rewrites exist only because Telethon's Markdown parser shows backslash escapes
verbatim, and in a rich table cell `\|` is load-bearing. It calls tsend once
instead of [agfi:tsend-retry], because tsend already retries network errors and
what remains (such as a backend without rich support) would make an unlimited
retry hang. It also takes `tsend_opts`. A source block keeps its language; one
without a language becomes an indented code block.

Checked live on 2026-09-29: each backend sent, edited and deleted one rich
message with a heading and a table, Telethon 1.45.0 on the bot session and the
Bot API through [agfi:org2tlg2]. The Telethon send was answered with
`Updates`, and the Bot API reported the blocks `paragraph, heading, table`.

## Copied message cleanup

[agfi:tlg-strip-metadata] strips Telegram Desktop headers with the year first
or last, such as `[2026/06/11 12:50] Name:` or `[6/11/2026  12:50] Name:`.
It removes the sender and any `in reply to` label, keeping quoted lines and
the rest of the message.

Run `tlg-strip-metadata` to clean the clipboard, or pass text as arguments
or on stdin. With terminal output, it copies the cleaned text before
reshaping right-to-left text for display. Pipe the output to another command
to leave the clipboard unchanged.
