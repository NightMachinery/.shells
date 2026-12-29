"""page_watch.py without network, model or desk."""

import contextlib
import io
import sys
import time
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import page_watch as pw  # noqa: E402

SPEC = {'title': 'T', 'question': 'Q?', 'urls': ['https://example.org/a'], 'every_days': 7}
LINE = 'The thing is not available in Germany yet.'


@pytest.fixture
def notes(tmp_path, monkeypatch):
    sent = []
    monkeypatch.setattr(pw, 'STATE', tmp_path)
    monkeypatch.setattr(pw, 'tell', lambda title, body: sent.append((title, body)))
    monkeypatch.setattr(pw, 'page_text', lambda url: LINE)
    return sent


def fetch(force=False):
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        pw.fetch('w', SPEC, force)
    return out.getvalue()


def state():
    return pw.read(pw.STATE / 'w.json')


def test_changed_page_is_shown_once_and_no_is_silent(notes):
    assert LINE in fetch()
    assert 'checked' not in state()
    pw.record('w', SPEC, {'verdict': 'no', 'quote': LINE})
    assert state()['verdict'] == 'no' and not notes
    assert fetch() == ''             # not due
    assert fetch(force=True) == ''   # unchanged


def test_yes_ends_the_watch(notes):
    fetch()
    pw.record('w', SPEC, {'verdict': 'yes', 'quote': LINE})
    assert notes[0][0] == 'T: yes'
    assert fetch(force=True) == ''


def test_invented_quote_becomes_unclear(notes):
    fetch()
    pw.record('w', SPEC, {'verdict': 'yes', 'quote': 'It is available everywhere now, surely.'})
    assert state()['verdict'] == 'unclear' and notes[0][0] == 'T: unclear'


def test_answer_without_a_fetched_page_is_refused(notes):
    with pytest.raises(ValueError):
        pw.record('w', SPEC, {'verdict': 'no', 'quote': LINE})


def test_failed_note_keeps_the_answer_open(notes, monkeypatch):
    fetch()
    monkeypatch.setattr(pw, 'tell', lambda *_: (_ for _ in ()).throw(OSError('no desk')))
    with pytest.raises(OSError):
        pw.record('w', SPEC, {'verdict': 'yes', 'quote': LINE})
    assert 'verdict' not in state()
    assert LINE in fetch()


def test_one_warning_when_the_page_keeps_failing(notes, monkeypatch):
    pw.write(pw.STATE / 'w.json', {'since': 0, 'checked': time.time() - 16 * pw.DAY})
    monkeypatch.setattr(pw, 'page_text', lambda url: (_ for _ in ()).throw(ValueError('hardly any text')))
    for _ in range(2):
        with pytest.raises(ValueError):
            fetch()
    assert [title for title, _ in notes] == ['T: the check keeps failing']


def test_one_warning_when_the_model_keeps_failing(notes):
    pw.write(pw.STATE / 'w.json', {'since': 0, 'checked': time.time() - 16 * pw.DAY})
    assert fetch() and not notes
    assert fetch() and fetch()
    assert len(notes) == 1
