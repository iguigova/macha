# Macha

Job applications for one person, generated from `jobs/profile/profile.txt`.
README.md states the skills and how the profile changes.

The goal is a job offer for interesting work. Every step serves it. A
document gives the hiring manager reasons to hire. A question to the user
asks only what would change what an employer reads. A check guards only
what could cost an application. Detail that serves none of these is left
out.

- Facts about the user live only in `profile.txt`, and who the user is
  in `~/.claude/credo.md`. Read them there; never copy a fact into
  another file.
- `out/` is scratch for the current application and is never committed.
- This repo commits through `~/.claude/scripts/tooling_commit.sh`, gated by
  `.claude/scripts/selftest.sh`; this clone is opted in to commit and to push
  (`tooling.commit` and `tooling.push`), so each commit is published.
- A note captured under a `job: ` topic is a queued job, and `/job:apply`
  is the skill that does it and closes it. README.md states the job log.
