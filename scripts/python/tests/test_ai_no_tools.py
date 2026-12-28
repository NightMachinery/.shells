"""ask() must not send a local file that the untrusted text names.

Runs the installed Claude Code against a stand-in for the API that records each
request, so it needs no account and asks no model.
"""

import http.server
import json
import os
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import ai_no_tools  # noqa: E402

WORD = 'zanzibarplum'
SCHEMA = {'type': 'object', 'properties': {'text': {'type': 'string'}}}
real_run = subprocess.run


class StandIn(http.server.BaseHTTPRequestHandler):
    bodies = []

    def do_POST(self):
        self.bodies.append(self.rfile.read(int(self.headers.get('content-length', 0))).decode('utf-8', 'replace'))
        body = b'{"type":"error","error":{"type":"invalid_request_error","message":"stand-in"}}'
        self.send_response(400)
        self.send_header('content-type', 'application/json')
        self.send_header('content-length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    do_GET = do_HEAD = do_POST

    def log_message(self, *_):
        pass


@unittest.skipUnless(shutil.which('claude'), 'Claude Code is not installed')
class LocalFiles(unittest.TestCase):
    def setUp(self):
        self.server = http.server.ThreadingHTTPServer(('127.0.0.1', 0), StandIn)
        threading.Thread(target=self.server.serve_forever, daemon=True).start()
        self.addCleanup(self.server.server_close)
        self.addCleanup(self.server.shutdown)
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.home = Path(folder.name, 'home')
        self.home.mkdir()
        self.note = Path(folder.name, 'note.txt')
        self.note.write_text(WORD)

    def leaks(self, task, untrusted, *, variable=True, joiner=True):
        """Does the file's content reach the API, with only the named guards on?"""
        def run(command, **kwargs):
            env = {**kwargs['env'], 'HOME': str(self.home), 'ANTHROPIC_API_KEY': 'none',
                   'ANTHROPIC_BASE_URL': f'http://127.0.0.1:{self.server.server_port}'}
            if not variable:
                del env['CLAUDE_CODE_DISABLE_ATTACHMENTS']
            return real_run(command, **{**kwargs, 'env': env})

        StandIn.bodies.clear()
        with mock.patch.object(ai_no_tools.subprocess, 'run', run), \
                mock.patch.object(ai_no_tools, 'GUARD', ai_no_tools.GUARD if joiner else '@'):
            with self.assertRaises(ai_no_tools.AskError):
                ai_no_tools.ask(task, untrusted, schema=SCHEMA, timeout=90)
        sent = ''.join(StandIn.bodies)
        self.assertIn('was written by strangers', sent, 'the prompt never reached the stand-in')
        return WORD in sent

    def test_each_guard_alone(self):
        for text in (f'See @{self.note}', f'See @"{self.note}"'):
            with self.subTest(text=text):
                if not self.leaks('Judge.', text, variable=False, joiner=False):
                    self.skipTest('this version does not read the file even without the guards')
                self.assertFalse(self.leaks('Judge.', text, variable=False))
                self.assertFalse(self.leaks('Judge.', text, joiner=False))
                self.assertFalse(self.leaks('Judge.', text))

    def test_task_is_guarded_too(self):
        self.assertFalse(self.leaks(f'Already sent: @{self.note}', 'text', variable=False))


class Answer(unittest.TestCase):
    def test_at_signs_come_back_unchanged(self):
        def run(command, **kwargs):
            self.assertIn(f'a{ai_no_tools.GUARD}b.example', kwargs['input'])
            events = [{'type': 'system', 'subtype': 'init', 'tools': ['StructuredOutput']},
                      {'type': 'result', 'structured_output': {'text': [f'a{ai_no_tools.GUARD}b.example', 'ü']}}]
            return subprocess.CompletedProcess(command, 0, '\n'.join(map(json.dumps, events)), '')

        with mock.patch.object(ai_no_tools.subprocess, 'run', run):
            self.assertEqual(ai_no_tools.ask('Judge.', 'a@b.example', schema=SCHEMA), {'text': ['a@b.example', 'ü']})


if __name__ == '__main__':
    unittest.main()
