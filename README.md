# macha

Job applications from one profile of facts, run through Claude Code:
nothing is made up, the profile learns from every application, and no
application is sent without two yeses.

Live at [iguigova.github.io/macha](https://iguigova.github.io/macha/): it
reads the profile from this repo and finds its work facts by a word from a
posting.

## How it works

`jobs/profile/` is the single source of truth: every resume, cover letter
and form answer is generated from it for the job at hand. The skills live
in `.claude/skills/` and load when Claude Code starts in this directory.
The steps `/job:apply` names, from picking a queued posting to closing its
note, live in `.claude/skills/job:apply/steps.md`.

```
/job:apply [<job-url> | <id>] # apply to one job; no argument takes the oldest queued one
/job:apply reply <id> <what>  # record an employer's reply to an application
/jobs:digest                  # mail the new postings at niche companies, found anew each run, that fit the profile
/linkedin:digest              # mail the user a ranked list of what matters in their LinkedIn feed
/news:digest                  # mail the day's world, tech and science news, ranked by breadth of coverage
/painpoints:digest            # mail the problems people asked strangers for help with, and what tech could do
```

With no argument and an empty queue, `/job:apply` first searches the
web, anew each run, for the companies behind open-source projects and
unusual problems in the profile's interests, which aggregators rarely
carry, and reads their boards. Then it searches company boards,
HN Who's Hiring, the remote job boards and LinkedIn, with search words
taken from the profile's interests. It keeps a
posting for the kind of work the profile looks for, in any stack. The
postings at the kind of team the profile says the user likes working
in rank first; the preferred stack only
ranks after that. It confirms each posting is open at its
source and drops the ones the job log already holds. It shows a ranked
shortlist, queues the jobs the user approves, and takes the first.
`.claude/scripts/job_board.sh` reads a Greenhouse, Ashby or Lever board, or
checks that one of its postings is open. `.claude/scripts/board_watch.py`
reads the boards `/jobs:digest` found that morning through it and
marks the postings it has not seen.

For each job, `/job:apply` reads the job, drafts a gap analysis, a one-page resume and a
cover letter, and pauses for approval. Before that pause, the `voice`
skill checks the letter and every free-form answer: a reviewer that
didn't write them reads them against My voice in the credo, the Job
application voice and texts the user liked or rejected. It then renders the PDFs into `out/`,
fills the form, and pauses again before submitting. A posting that takes
applications by email gets one, sent from the user's address by
`.claude/scripts/apply_mail.py` through the digests' Gmail login. The documents take
their look from `jobs/templates/style.css`. Every run ends with a journal
entry closing the job's note with what happened, then checks the
profile for contradictions, duplicates, copies, lines holding more than
one fact and qualifiers that read as a limit, by the principles in the
credo. `.claude/scripts/profile_lint.sh` lists the lines that join two
sentences or two clauses, or carry a redundant "professional"; a list of
facts joined by commas is found by reading.

## The profile

The profile is a set of single facts, one per line, in
`jobs/profile/profile.txt`: identity, experience, career history, education
and application answers. How a line's qualifiers are read is stated in
`.claude/skills/job:apply/steps.md` (Evidence).
Who the user is and how they work lives in `~/.claude/credo.md`, which the
global CLAUDE.md loads in every project. How writing for an employer
sounds is the Job application voice, `.claude/voices/job-application.md`,
beside the samples it was judged on in `.claude/voices/samples.json`; the
application formats live in `/job:apply`. A fact appears once: a change updates its line,
never adds a second version. `/job:apply` asks for each fact a job weighs
that the profile lacks, and writes the answers and corrections at once.
Every change is committed through `~/.claude/scripts/tooling_commit.sh`,
gated by `.claude/scripts/selftest.sh`, and a changed skill description by
its prompts in `.claude/skill_triggers.json`. The notable repositories are not listed in the
profile: it names the GitHub site, https://iguigova.github.io, which
lists them, and `/job:apply` reads it there.

## The job log

Every job is a note in the journal's queue, written by
`journal.sh -n` into `.claude/session_history.md`, which git ignores, so
the log stays on this machine. A job's note is
`<Company> — <Role>: <url>`, captured under the topic
`job: <Company> — <Role>`. `.claude/topic_kinds` lists `job`, so the
journal writer takes that topic without a ticket key.

A note is open while the job waits, and closed by `--placed` with
what happened: applied, the posting found closed, or skipped and why.
`/job:apply` with no argument takes the oldest open job note and closes it.
The queue lists the open job notes, and with `--closed` the closed ones:

```bash
~/.claude/scripts/journal_queue.sh --topic "job: " --show
~/.claude/scripts/journal_queue.sh --closed --topic "job: " --show
```

A queued job's first entry names where it was found. `/job:apply reply
<id> <what happened>` records an employer's reply under the job's topic,
and `.claude/scripts/job_log.py` counts, per source, the jobs found,
applied to and replied to, so the sources that lead to interviews show.

A freelance or contract posting is a job: it is found and applied to as one.

## The digests

A digest skill, `/<name>:digest`, reads one source, ranks what matters in
it, and mails the list with `.claude/scripts/digest_mail.py`: the subject
is the day's main claim, and each item says who said it, what it says and
why it matters, followed by what is safe to skip. It goes from and to the
address the profile's email line states, through smtp.gmail.com:587 with a
Gmail app password in `.secrets/gmail-app-password`, mode 600; git ignores
`.secrets/`. Each day's read and list stay in `digest/<name>/`, also
ignored.

`/linkedin:digest` reads the LinkedIn feed in the saved login. Each item
links to its author's recent posts, since LinkedIn's feed markup carries
no post ID.

`/news:digest` reads the RSS feeds `.claude/skills/news:digest/sources.tsv`
lists, world, tech and science outlets across countries and owners,
through `.claude/scripts/feed_fetch.py`. It ranks a story by how many of
those outlets, in how many countries, carry it, so no one outlet's choice
decides; a story one outlet carries is left out, except a science story
whose peer-reviewed paper is found and linked. Each item states what the
outlets agree on and attributes any claim one side makes.

`/painpoints:digest` reads the last seven days of questions on the
Stack Exchange life sites `.claude/skills/painpoints:digest/sites.tsv`
lists, through `.claude/scripts/stackexchange_fetch.py` and the public API
with no key. It keeps the problems people have in their own lives, groups
the questions that ask the same one, ranks them by how many ask it and
how many read it, and says what a tool could do about each; a question
an earlier digest mailed is not mailed again. Reddit was the first
choice of source, but its API now needs Reddit's approval first.

`/jobs:digest` finds niche companies anew each morning by web search
from the profile's interests, reads their boards through
`board_watch.py`, keeps the postings first seen since its last send
and posted in the last 14 days, checks each at its source as
`/job:apply` does, and mails the ones that fit, ranked as `/job:apply`'s shortlist, each with the profile facts it
fits and its gaps. A posting is marked seen after a send, or on a morning
none fits, when nothing is mailed; a failed send leaves it for the next
morning.

`.claude/scripts/digest.sh install <name>…` enables the systemd user timer
`digest@<name>.timer`, which runs the skill at 07:00 each day, headless,
and catches up on a missed morning. A timer reads no shell profile, so
`install` writes the directory of the playwright server's command (`npx`)
into the service's PATH; a new node version is followed by `install`
again. A run authenticates with the one-year token `claude setup-token`
prints, saved as `.secrets/claude-oauth-token`, mode 600, and with the
saved login while that file is absent. A run whose skill found nothing
to mail logs a quiet day; any other run that sends nothing opens a
journal note naming why; `.claude/digest/<name>.log` holds each run, and
`digest.sh status` shows each timer and each last send.

## The page

`index.html` and `demo/` are the page: it reads `jobs/profile/profile.txt`
and the news digest's `sources.tsv` from this repo as it loads, finds the
profile's work facts by a word from a posting, and lists the outlets.
`.nojekyll` has Pages serve the repo as it is, `.claude/` included.

## Use it

macha runs on [dotclaude](https://github.com/iguigova/dotclaude), the
Claude Code setup at `~/.claude`: its journal, notes and commit scripts
are the `~/.claude/scripts/` this README names. With that in place, add
the browser server and start Claude Code in your clone:

```bash
claude mcp add --scope user --transport stdio playwright -- npx -y @playwright/mcp \
  --isolated --storage-state ~/.config/playwright-mcp/state.json
cd macha && claude
```

Then replace `jobs/profile/profile.txt` with your own facts, one per line.

Each session's browser starts from the logins saved in the file that
`~/.claude.json` passes the playwright server as `--storage-state`. A site
that needs one (LinkedIn, an ATS) is logged into with
`~/.claude/scripts/playwright_login.sh <login-url>`, which saves the login
for every later session.

## Edges

- It runs in Claude Code, with a person at both approvals. It never sends
  an application on its own.
- A site behind a login stops the run until you log in once. The login is
  saved for every later run.
- LinkedIn's feed carries no post IDs, so a digest item links to its
  author's recent posts.
- Reddit isn't a source: its API needs Reddit's approval first.

## Licence

MIT. See [LICENSE](LICENSE).
