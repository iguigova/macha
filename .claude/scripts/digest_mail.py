#!/usr/bin/env python3
"""digest_mail.py — mail the daily digest to the user, from and to the
address the profile's line "My email is <address>." states.

  digest_mail.py DIGEST.json [--stamp FILE]
  digest_mail.py --dry-run DIGEST.json   # print the message; send nothing
  digest_mail.py --self-test

DIGEST.json is:

  {"subject": "...",                # the most useful takeaway
   "themes": [{"heading": "...", "paragraphs": ["...", ...]}, ...],
   "apply": ["...", ...],           # what to try; [] reads "Nothing today."
   "read": [{"title": "...", "link": "..."}, ...],   # link may be ""
   "failed": ["...", ...]}          # each source that failed; may be absent

The body is plain text with an HTML copy: the themes, "Apply this", then
"What I read" with the failed sources last. It logs in to
smtp.gmail.com:587 over STARTTLS with the Gmail app password in the project
secret `gmail-app-password` (`~/.claude/scripts/secret_file.sh`), a file
that must be mode 600. A send that succeeds writes "<local time and its UTC
offset> sent: <subject>" to the --stamp file; any failure exits 1 naming
it, and writes no stamp.
"""
import html
import json
import re
import smtplib
import stat
import subprocess
import sys
import tempfile
from datetime import datetime, timedelta, timezone
from email.message import EmailMessage
from pathlib import Path

sys.path.insert(0, str(Path.home() / ".claude/scripts"))

ROOT = Path(__file__).resolve().parents[2]
PROFILE = ROOT / "jobs/profile/profile.txt"
SMTP_HOST, SMTP_PORT = "smtp.gmail.com", 587
SECRET = "gmail-app-password"
NOTHING = "Nothing today."


class Refused(Exception):
    pass


def profile_address(profile: Path) -> str:
    for line in profile.read_text().splitlines():
        m = re.fullmatch(r"My email is (\S+@\S+)\.", line.strip())
        if m:
            return m.group(1)
    raise Refused(f'{profile} has no line "My email is <address>."')


def app_password() -> str:
    run = subprocess.run([str(Path.home() / ".claude/scripts/secret_file.sh"), SECRET],
                         cwd=ROOT, capture_output=True, text=True)
    if run.returncode != 0:
        raise Refused(run.stderr.strip() or f"no secret {SECRET}")
    path = Path(run.stdout.strip())
    if stat.S_IMODE(path.stat().st_mode) & 0o077:
        raise Refused(f"{path} is readable by others; chmod 600 it")
    return path.read_text().strip()


def read_text(piece: dict) -> str:
    return f"- {piece['title']}" + (f"\n  {piece['link']}" if piece["link"] else "")


def body_text(d: dict) -> str:
    themes = ["\n\n".join([t["heading"].upper(), *t["paragraphs"]]) for t in d["themes"]]
    apply = "\n".join(f"- {a}" for a in d["apply"]) or NOTHING
    read = "\n".join(map(read_text, d["read"]))
    blocks = [*themes, f"APPLY THIS\n\n{apply}", f"WHAT I READ\n\n{read}", *d.get("failed", [])]
    return "\n\n".join(blocks) + "\n"


def items_html(items: list) -> str:
    return "<ul>" + "".join(f"<li>{i}</li>" for i in items) + "</ul>"


def read_html(piece: dict) -> str:
    title = html.escape(piece["title"])
    return f'<a href="{html.escape(piece["link"])}">{title}</a>' if piece["link"] else title


def theme_html(theme: dict) -> str:
    paragraphs = "".join(f"<p>{html.escape(p)}</p>" for p in theme["paragraphs"])
    return f"<h2>{html.escape(theme['heading'])}</h2>{paragraphs}"


def body_html(d: dict) -> str:
    apply = items_html([html.escape(a) for a in d["apply"]]) if d["apply"] else f"<p>{NOTHING}</p>"
    parts = [*map(theme_html, d["themes"]),
             f"<h2>Apply this</h2>{apply}",
             f"<h2>What I read</h2>{items_html([read_html(p) for p in d['read']])}",
             *(f"<p>{html.escape(f)}</p>" for f in d.get("failed", []))]
    return '<html lang="en"><body>' + "\n".join(parts) + "</body></html>\n"


def message(d: dict, address: str) -> EmailMessage:
    if not d["subject"].strip() or not d["themes"] or not d["read"]:
        raise Refused("the digest needs a subject, a theme and a piece read")
    msg = EmailMessage()
    msg["Subject"] = d["subject"]
    msg["From"] = msg["To"] = address
    msg.set_content(body_text(d))
    msg.add_alternative(body_html(d), subtype="html")
    return msg


def send(msg: EmailMessage, password: str, smtp=smtplib.SMTP) -> None:
    with smtp(SMTP_HOST, SMTP_PORT, timeout=60) as s:
        s.starttls()
        s.login(msg["From"], password)
        s.send_message(msg)


def stamp_line(subject: str, now: datetime) -> str:
    return f"{now:%Y-%m-%d %H:%M %z} sent: {subject}\n"


def main(argv: list) -> int:
    dry = argv[:1] == ["--dry-run"]
    args = argv[1:] if dry else argv
    stamp = None
    if len(args) == 3 and args[1] == "--stamp":
        stamp = Path(args[2])
        args = args[:1]
    if len(args) != 1:
        print(__doc__.split("\n\n")[1], file=sys.stderr)
        return 2
    try:
        d = json.loads(Path(args[0]).read_text())
        msg = message(d, profile_address(PROFILE))
        if dry:
            print(f"Subject: {msg['Subject']}\nTo: {msg['To']}\n\n{body_text(d)}", end="")
            return 0
        send(msg, app_password())
    except (Refused, OSError, AttributeError, KeyError, TypeError, ValueError, smtplib.SMTPException) as e:
        print(f"digest_mail.py: {type(e).__name__}: {e}", file=sys.stderr)
        return 1
    if stamp:
        stamp.write_text(stamp_line(msg["Subject"], datetime.now().astimezone()))
    print(f"digest_mail.py: sent \"{msg['Subject']}\" to {msg['To']}", file=sys.stderr)
    return 0


def self_test() -> int:
    from tap import Tap
    t = Tap()
    d = {"subject": "Try smaller reviews",
         "themes": [{"heading": "Code <review>", "paragraphs": ["Teams merge more.", "It matters."]},
                    {"heading": "World", "paragraphs": ["A vote was held."]}],
         "apply": ["Split one & see."],
         "read": [{"title": "CI <gap>", "link": "https://a.example/1?x=1&y=2"},
                  {"title": "A post by Ryan", "link": ""}],
         "failed": ["News wasn't read: 13 of 25 feeds failed."]}
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        prof = tmp / "profile.txt"
        prof.write_text("My name is A.\nMy email is a@example.com.\n")
        t.check(profile_address(prof) == "a@example.com", "the address is the profile's email line")
        (tmp / "none.txt").write_text("My name is A.\n")
        try:
            profile_address(tmp / "none.txt")
            t.check(False, "a profile with no email line is refused")
        except Refused:
            t.check(True, "a profile with no email line is refused")

    text = body_text(d)
    t.check(text == ("CODE <REVIEW>\n\nTeams merge more.\n\nIt matters.\n\nWORLD\n\nA vote was held.\n\n"
                     "APPLY THIS\n\n- Split one & see.\n\n"
                     "WHAT I READ\n\n- CI <gap>\n  https://a.example/1?x=1&y=2\n- A post by Ryan\n\n"
                     "News wasn't read: 13 of 25 feeds failed.\n"),
            "the text runs the themes, what to apply, what was read, then what failed", text)
    page = body_html(d)
    t.check("<h2>Code &lt;review&gt;</h2><p>Teams merge more.</p><p>It matters.</p>" in page
            and "<li>Split one &amp; see.</li>" in page, "the HTML is escaped", page)
    t.check('<li><a href="https://a.example/1?x=1&amp;y=2">CI &lt;gap&gt;</a></li><li>A post by Ryan</li>' in page,
            "a piece read is a link only when it has one", page)
    t.check("<p>News wasn&#x27;t read: 13 of 25 feeds failed.</p>" in page, "the HTML names what failed", page)
    quiet = {k: v for k, v in d.items() if k != "failed"} | {"apply": []}
    t.check("APPLY THIS\n\nNothing today.\n" in body_text(quiet)
            and "<h2>Apply this</h2><p>Nothing today.</p>" in body_html(quiet),
            "with nothing to apply it says so", body_text(quiet))

    msg = message(d, "a@example.com")
    t.check(msg["Subject"] == "Try smaller reviews", "the subject is the takeaway")
    t.check(msg["From"] == msg["To"] == "a@example.com", "it is from and to the profile's address")
    kinds = [p.get_content_type() for p in msg.iter_parts()]
    t.check(kinds == ["text/plain", "text/html"] and not list(msg.iter_attachments()),
            "it carries the text and an HTML copy, and no attachment", repr(kinds))
    for part, empty in (("subject", " "), ("themes", []), ("read", [])):
        try:
            message({**d, part: empty}, "a@example.com")
            t.check(False, f"a digest with no {part} is refused")
        except Refused:
            t.check(True, f"a digest with no {part} is refused")

    mst = timezone(timedelta(hours=-7))
    t.check(stamp_line("T", datetime(2026, 11, 7, 22, 2, tzinfo=mst)) == "2026-11-07 22:02 -0700 sent: T\n",
            "the stamp gives the local date and time with its offset")

    calls = []

    class FakeSMTP:
        def __init__(self, host, port, timeout):
            calls.append(("connect", host, port))
        def __enter__(self): return self
        def __exit__(self, *a): return False
        def starttls(self): calls.append(("starttls",))
        def login(self, user, pw):
            calls.append(("login", user, pw))
            if pw != "good":
                raise smtplib.SMTPAuthenticationError(535, b"bad")
        def send_message(self, m): calls.append(("send", m["Subject"]))

    send(msg, "good", FakeSMTP)
    t.check(calls == [("connect", "smtp.gmail.com", 587), ("starttls",),
                      ("login", "a@example.com", "good"), ("send", "Try smaller reviews")],
            "it logs in to Gmail over STARTTLS before it sends", repr(calls))
    calls.clear()
    try:
        send(msg, "bad", FakeSMTP)
        t.check(False, "a refused login raises and sends nothing")
    except smtplib.SMTPAuthenticationError:
        t.check(not any(c[0] == "send" for c in calls), "a refused login raises and sends nothing", repr(calls))
    return t.end()


if __name__ == "__main__":
    if sys.argv[1:] == ["--self-test"]:
        sys.exit(self_test())
    if sys.argv[1:2] in (["-h"], ["--help"]):
        print(__doc__)
        sys.exit(0)
    sys.exit(main(sys.argv[1:]))
