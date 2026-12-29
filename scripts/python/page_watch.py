#!/usr/bin/env python3
"""Watch public web pages for one thing to become true, and say so on Telegram.

Each watch is a file ~/.config/page-watch/NAME.toml:

    title = "Skydive for Plus or Pro in Germany"
    question = "Can people in Germany use Skydive with ChatGPT Plus or Pro?"
    urls = ["https://..."]
    every_days = 7

`page_watch.py schedule NAME' creates its schedule in Paseo, or updates it after
an edit of the file. Each daily run has three parts:

1. `fetch NAME' prints the pages if the watch is due and they changed. Otherwise
   it prints nothing, and Paseo asks no model.
2. A model without any tools answers yes, no or unclear with a sentence from the
   page.
3. `record NAME' reads that answer. The sentence must really be on the page.

A yes ends the watch; to start it again, delete its state in
~/.local/state/page-watch/.
"""

import argparse
import hashlib
import html
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import tomllib
import urllib.request
from pathlib import Path

CONFIG = Path.home() / '.config/page-watch'
STATE = Path.home() / '.local/state/page-watch'
DAY = 86400
MAX_BYTES = 5_000_000
MAX_TEXT = 60_000
SCHEMA = {
    'type': 'object', 'additionalProperties': False, 'required': ['verdict', 'quote'],
    'properties': {
        'verdict': {'type': 'string', 'enum': ['yes', 'no', 'unclear']},
        'quote': {'type': 'string', 'description': 'One sentence or line copied exactly from the text'},
    },
}


def page_text(url):
    if not url.startswith('https://'):
        raise ValueError(f'not https: {url}')
    request = urllib.request.Request(url, headers={'User-Agent': 'curl/8.7.1', 'Accept': '*/*'})
    with urllib.request.urlopen(request, timeout=40) as response:
        source = response.read(MAX_BYTES).decode('utf-8', 'replace')
    source = re.sub(r'(?is)<(script|style|svg|noscript)\b.*?</\1>', ' ', source)
    source = re.sub(r'(?i)</?(p|div|li|ul|ol|h[1-6]|br|tr|table|section|article)\b[^>]*>', '\n', source)
    source = html.unescape(re.sub(r'<[^>]+>', ' ', source))
    lines = (' '.join(line.split()) for line in source.splitlines())
    text = '\n'.join(line for line in lines if line)
    if len(text) < 500:
        raise ValueError(f'hardly any text: {url}')
    return text


def squash(text):
    return re.sub(r'\W+', ' ', text).strip().casefold()


def tell(title, body):
    """Send a Telegram message as plain text. agent-desk takes notes from agent sessions only."""
    command = '[[ -n ${tlg_heart-} ]] && command tsend --parse-mode=none -- "${tlg_heart}" "$1"'
    subprocess.run(['zsh', '-lc', command, 'page-watch', f'{title}\n\n{body}'],
                   check=True, capture_output=True, timeout=90)


def write(file, value):
    temporary = file.with_suffix('.tmp')
    temporary.write_text(json.dumps(value, ensure_ascii=False))
    temporary.replace(file)


def read(file):
    return json.loads(file.read_text()) if file.exists() else {}


def warn_if_overdue(spec, state, now, reason):
    """Say once that the check keeps failing."""
    last = state.get('checked', state['since'])
    if now - last > (2 * spec['every_days'] + 1) * DAY and not state.get('warned'):
        tell(f'{spec["title"]}: the check keeps failing',
             f'No successful check for {int((now - last) / DAY)} days. Last error:\n\n{reason[:300]}')
        state['warned'] = True


def fetch(name, spec, force):
    file, asked = STATE / f'{name}.json', STATE / f'{name}.asked.json'
    state, now = read(file), time.time()
    state.setdefault('since', now)
    #: Three hours of slack, so a daily run never slips to the day after.
    due = now - state.get('checked', 0) >= spec['every_days'] * DAY - 3 * 3600
    if state.get('verdict') == 'yes' or not (due or force):
        return
    try:
        if asked.exists():
            #: `record' deletes this file, so the last run stopped after `fetch'.
            warn_if_overdue(spec, state, now, 'The model gave no usable answer.')
        text = '\n\n'.join(f'PAGE {url}\n{page_text(url)}' for url in spec['urls'])
        if len(text) > MAX_TEXT:
            raise ValueError(f'{len(text)} characters are too many')
        digest = hashlib.sha256((spec['question'] + text).encode()).hexdigest()
        if digest == state.get('digest'):
            state.update(checked=now, warned=False)
            asked.unlink(missing_ok=True)
        else:
            write(asked, {'digest': digest, 'text': text})
            print(text)
    except (OSError, ValueError) as error:
        warn_if_overdue(spec, state, now, str(error))
        raise
    finally:
        write(file, state)


def record(name, spec, answer):
    """Check the answer, report a yes or an unclear one, and only then save it."""
    file, asked = STATE / f'{name}.json', STATE / f'{name}.asked.json'
    state, page = read(file), read(asked)
    if not page:
        raise ValueError('there is no fetched page to check this answer against')
    verdict, quote = answer.get('verdict'), ' '.join(str(answer.get('quote', '')).split())[:400]
    if verdict not in ('yes', 'no', 'unclear'):
        raise ValueError('unusable verdict')
    if verdict != 'unclear' and not (len(squash(quote)) > 15 and squash(quote) in squash(page['text'])):
        verdict, quote = 'unclear', 'The answer came without a sentence that is on the page.'
    if verdict != 'no':
        links = '\n'.join(spec['urls'])
        lead = {'yes': 'It looks like yes. This watch has switched itself off.',
                'unclear': 'The pages changed and no longer give a clear answer. The watch goes on.'}[verdict]
        tell(f'{spec["title"]}: {verdict}', f'{lead}\n\nQuestion: {spec["question"]}\n\n'
             f'From the page: {quote}\n\n{links}')
    state.update(digest=page['digest'], verdict=verdict, quote=quote, checked=time.time(), warned=False)
    write(file, state)
    asked.unlink()
    print(f'Recorded: {verdict}')


def schedule(name, spec, cron, model):
    """Create the Paseo schedule of this watch, or update the one that has its name."""
    title = f'Page watch: {spec["title"]}'
    listed = subprocess.run(['paseo', 'schedule', 'ls', '--json'], check=True, capture_output=True, text=True)
    ids = [s['id'] for s in json.loads(listed.stdout) if s['name'] == title]
    if len(ids) > 1:
        raise ValueError(f'several schedules are called {title!r}: {", ".join(ids)}')
    command = [shutil.which('python3') or sys.executable, str(Path(__file__).resolve())]
    prompt = (f'Question: {spec["question"]}\nAnswer from the web pages below. Answer yes only if the text says so '
              'plainly, no if it says otherwise (for example, only elsewhere or only for others), unclear if it does '
              'not settle it. Copy the one sentence that decides it.')
    with tempfile.NamedTemporaryFile('w', suffix='.json') as schema:
        json.dump(SCHEMA, schema)
        schema.flush()
        options = ['--name', title, '--cron', cron, '--timezone', 'Europe/Berlin', '--provider', f'claude/{model}',
                   '--cwd', str(Path(__file__).resolve().parents[1]), '--no-tools', '--answer-schema', schema.name,
                   '--before-json', json.dumps([*command, 'fetch', name]), '--before-timeout', '300',
                   '--after-json', json.dumps([*command, 'record', name])]
        verb = ['update', ids[0], '--prompt', prompt] if ids else ['create', prompt]
        subprocess.run(['paseo', 'schedule', *verb, *options], check=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = parser.add_subparsers(dest='command', required=True)
    fetch_cmd = sub.add_parser('fetch', help='print the pages if the model has to read them')
    fetch_cmd.add_argument('--force', action=argparse.BooleanOptionalAction, default=False,
                           help='check even when not due (default: %(default)s)')
    record_cmd = sub.add_parser('record', help='read the answer (JSON) from standard input')
    schedule_cmd = sub.add_parser('schedule', help='create or update the schedule in Paseo')
    schedule_cmd.add_argument('--cron', default='12 16 * * *', help='default: %(default)s')
    schedule_cmd.add_argument('--model', default='claude-sonnet-5-6', help='default: %(default)s')
    for command in (fetch_cmd, record_cmd, schedule_cmd):
        command.add_argument('name', help='the watch: NAME of NAME.toml')
    args = parser.parse_args()
    STATE.mkdir(parents=True, exist_ok=True)
    try:
        spec = tomllib.loads((CONFIG / f'{args.name}.toml').read_text())
        if args.command == 'fetch':
            fetch(args.name, spec, args.force)
        elif args.command == 'record':
            record(args.name, spec, json.load(sys.stdin))
        else:
            schedule(args.name, spec, args.cron, args.model)
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        sys.exit(f'{args.name}: {error}')


if __name__ == '__main__':
    main()
