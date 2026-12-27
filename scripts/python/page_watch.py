#!/usr/bin/env python3
"""Watch public web pages for one thing to become true, and say so on agent-desk.

Each watch is a file ~/.config/page-watch/NAME.toml:

    title = "Skydive for Plus or Pro in Germany"
    question = "Can people in Germany use Skydive with ChatGPT Plus or Pro?"
    urls = ["https://..."]
    every_days = 7

`page_watch.py run' checks the watches that are due (cron runs it daily, so a
sleeping Mac only delays a check). A script fetches the pages and a model
without any tools (ai_no_tools.py) answers yes, no or unclear with a sentence
from the page; the sentence must really be there. Unchanged pages are not asked
about again. A yes ends the watch; to start it again, delete its state in
~/.local/state/page-watch/.
"""

import argparse
import hashlib
import html
import json
import re
import shutil
import subprocess
import sys
import time
import tomllib
import urllib.request
from pathlib import Path

from ai_no_tools import AskError, ask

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
    desk = shutil.which('agent-desk') or str(Path.home() / 'go/bin/agent-desk')
    node = 'watches/coord'
    subprocess.run([desk, 'join', node, '--project', 'page-watch'], capture_output=True, timeout=60)
    subprocess.run([desk, 'tell', '--node', node, '--notify', '--title', title],
                   input=body, text=True, check=True, capture_output=True, timeout=60)


def check(name, spec, state):
    """Do one check; return (verdict, quote)."""
    pages = {url: page_text(url) for url in spec['urls']}
    text = '\n\n'.join(f'PAGE {url}\n{body}' for url, body in pages.items())
    if len(text) > MAX_TEXT:
        raise ValueError(f'{len(text)} characters are too many')
    digest = hashlib.sha256((spec['question'] + text).encode()).hexdigest()
    if digest == state.get('digest'):
        return state['verdict'], state['quote']
    answer = ask(f'Question: {spec["question"]}\nAnswer yes only if the text says so plainly, no if it '
                 'says otherwise, unclear if it does not settle it. Copy the one sentence that decides it.',
                 text, schema=SCHEMA)
    verdict, quote = answer.get('verdict'), ' '.join(str(answer.get('quote', '')).split())[:400]
    if verdict not in ('yes', 'no', 'unclear'):
        raise AskError('unusable verdict')
    if verdict != 'unclear' and not (len(squash(quote)) > 15 and squash(quote) in squash(text)):
        verdict, quote = 'unclear', 'The answer came without a sentence that is on the page.'
    state.update(digest=digest, verdict=verdict, quote=quote)
    if verdict != 'no':
        links = '\n'.join(f'- {url}' for url in spec['urls'])
        lead = {'yes': '**It looks like yes.** This watch has switched itself off.',
                'unclear': '**The pages changed and no longer give a clear answer.** The watch goes on.'}[verdict]
        shown = re.sub(r'[<>`\[\]*_]', '', quote)
        tell(f'{spec["title"]}: {verdict}', f'{lead}\n\nQuestion: {spec["question"]}\n\n'
             f'From the page:\n\n> {shown}\n\n{links}\n')
    return verdict, quote


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('command', choices=['run'])
    parser.add_argument('names', nargs='*', help='only these watches')
    parser.add_argument('--force', action=argparse.BooleanOptionalAction, default=False,
                        help='check even when not due (default: %(default)s)')
    args = parser.parse_args()
    STATE.mkdir(parents=True, exist_ok=True)
    failed = False
    for path in sorted(CONFIG.glob('*.toml')):
        name = path.stem
        if args.names and name not in args.names:
            continue
        spec = tomllib.loads(path.read_text())
        file = STATE / f'{name}.json'
        state = json.loads(file.read_text()) if file.exists() else {}
        now = time.time()
        state.setdefault('since', now)
        #: Three hours of slack, so a daily run never slips to the day after.
        due = now - state.get('checked', 0) >= spec['every_days'] * DAY - 3 * 3600
        if state.get('verdict') == 'yes' or not (due or args.force):
            continue
        try:
            verdict, quote = check(name, spec, state)
            state.update(checked=now, warned=False)
            print(f'{time.strftime("%F %T")} {name}: {verdict}: {quote[:200]}')
        except (AskError, OSError, ValueError, subprocess.SubprocessError) as error:
            failed = True
            print(f'{time.strftime("%F %T")} {name}: failed: {error}', file=sys.stderr)
            last = state.get('checked', state['since'])
            if now - last > (2 * spec['every_days'] + 1) * DAY and not state.get('warned'):
                tell(f'{spec["title"]}: the check keeps failing',
                     f'No successful check for {int((now - last) / DAY)} days. Last error:\n\n> '
                     + re.sub(r'[<>`\[\]*_]', '', str(error))[:300] + '\n')
                state['warned'] = True
        temporary = file.with_suffix('.tmp')
        temporary.write_text(json.dumps(state, ensure_ascii=False))
        temporary.replace(file)
    return int(failed)


if __name__ == '__main__':
    sys.exit(main())
