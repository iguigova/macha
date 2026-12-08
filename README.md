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
/digest                       # mail one digest of the day's news and LinkedIn feed: why it matters, what to apply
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
checks that one of its postings is open.

For each job, `/job:apply` reads the job, drafts a gap analysis, a one-page resume and a
cover letter, and pauses for approval. Before that pause, the `voice`
skill checks the letter and every free-form answer: a reviewer that
didn't write them reads them against My voice in the credo, the Job
application voice and texts the user liked or rejected. It then renders the PDFs into `out/`,
fills the form, and pauses again before submitting. A posting that takes
applications by email gets one, sent from the user's address by
`.claude/scripts/apply_mail.py` through the digest's Gmail login. The documents take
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

## The digest

`/digest` mails one email a day, about 800 words grouped by theme: what the
news and the LinkedIn feed say, why it matters to the user, one to three
things to apply, and a link to each piece read. `.claude/scripts/digest.sh`
runs it and holds the prompt; its `--help` states each step, each failure
and the timer.

The news comes from the RSS feeds `.claude/skills/digest/sources.tsv` lists,
world, tech and science outlets across countries and owners, read by
`.claude/scripts/feed_fetch.py`. A story ranks by how many of those outlets,
in how many countries, carry it, so no one outlet's choice decides; a story
one outlet carries is left out, except a science story whose peer-reviewed
paper is found. The LinkedIn feed is read in the saved login by
`.claude/scripts/linkedin_read.sh`. The profile is background for why a story
matters, and has no say in which stories are covered.

The writing step runs Claude in restricted mode: it can open web pages and
read `digest/` and `jobs/profile/`, and nothing else, so a post or a page
can't make it run a command or read a secret. Any web address in the result
that was not gathered is removed before it is mailed.

`.claude/scripts/digest_mail.py` sends from and to the address the profile's
email line states, through smtp.gmail.com:587 with a Gmail app password in
`.secrets/gmail-app-password`, mode 600; git ignores `.secrets/`. A run
authenticates with the one-year token `claude setup-token` prints, saved as
`.secrets/claude-oauth-token`, mode 600. What was read and sent stays in
`digest/` for 14 days, also ignored.

`.claude/scripts/digest.sh install` enables the systemd user timer
`digest.timer`, which runs at 07:00 each day and catches up on a missed
morning; a new node version is followed by `install` again. A run that sends
nothing opens a journal note naming why. `digest.sh status` shows the timer
and the last send.

## The page

`index.html` and `demo/` are the page: it reads `jobs/profile/profile.txt`
and the digest's `sources.tsv` from this repo as it loads, finds the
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
- LinkedIn's feed carries no post IDs, so the digest links a post to its
  author's recent posts.

## Licence

MIT. See [LICENSE](LICENSE).
