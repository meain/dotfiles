---
name: tsk
description: Manage tasks with the tsk CLI (markdown task files with waits, blockers, snooze, recurrence, contexts, queries). Use for /tsk, "tsk", "add a task", "what's next", "what am I waiting on", "mark done", "snooze this", "log progress on a task", "why is this task hidden".
---

# tsk

Install: `go install github.com/meain/tsk@latest` (or `go install .` from a checkout); the binary lands in the Go bin dir, which must be on `PATH`. `tsk --version` prints the version and commit.

Tasks are markdown files in the vault at `$TSK_VAULT/Tsk/YYYY-MM/<Title>.md`. Always use the CLI, with `--json`, and parse the output.

## Verbs

| Want | Command |
| --- | --- |
| Capture (inbox) | `tsk add "Title"` (goes to the inbox), `printf 'a\nb\n' \| tsk add -` (one inbox task per line) |
| Add decided (idempotent) | `tsk add "Title" --todo --key PROJ-123 [--due fri --priority high --project p --tag t --wait "who" --until +3d]` |
| Inbox / triage | `tsk inbox` (oldest first), `tsk triage <ref>... [--scheduled d --due d --priority p --project p --tag t --wait "who" --until d --force]` |
| What now | `tsk next --json` (`--explain`, `--all`, `--actionable`), `tsk today`, `tomorrow`, `week`, `overdue`, `slip` |
| List/filter | `tsk ls --json [--status all --project p --tag t --waiting --blocked --sort score\|due\|created\|id]` |
| Detail | `tsk show <ref> --json` |
| Start / done / drop / reopen | `tsk start <ref>`, `tsk done <ref>...`, `tsk drop <ref>`, `tsk reopen <ref>` |
| Glance | `tsk status` (`--line` one-liner, `--md`, `--widget`) |
| Progress note | `tsk log <ref> "text" [--ref url]` or `tsk log <ref> -` (text on stdin) |
| Task body | `tsk add "T" --body -` / `--body-file f`, `tsk note <ref> --append -`, `tsk note <ref> --set -` |
| Waiting on someone | `tsk wait <ref> "on whom" [--until date --ref url]`, `tsk wait <ref> --clear <n or text>`, `--clear-all` |
| Park (waiting, no date) | `tsk park <ref> ["what it waits on"] [--until date --ref url]` |
| Subtasks | `tsk add "Step" --parent <ref>`, `tsk edit <ref> --parent <ref\|none>`, `tsk children <ref>`; lists nest children under the parent, `--flat` turns it off; `-q parent:<ref>`, `has:parent`, `has:children` |
| Blockers | `tsk dep <ref> --on <ref>` / `--rm <ref>`, `tsk graph <ref>` |
| Dates | `tsk move <ref> --due <d> --scheduled <d>`, `tsk snooze <ref> --until <d>` (`--clear`) |
| Fields | `tsk edit <ref> --title/--status/--priority/--project/--tag/--key/--link/--every/--ctx ...` |
| Why hidden / ranked low | `tsk why <ref>` |
| Waits overview | `tsk waiting --json` |
| Context | `tsk ctx` (show), `tsk ctx work`, `tsk ctx all`, `tsk ctx ls`; `--ctx X` per call; `add`/`edit --ctx X` |
| Query | `-q '<query>'` on any list/view: `tsk ls -q 'project:web and due<fri' --json`, `tsk count -q overdue` |
| Saved views | `tsk view save <name> -q '<query>'`, `tsk view <name>`, `tsk view ls`, `tsk view rm <name>` |
| Markdown backlog | `tsk backlog [--out FILE] [-q Q] [--json]` (stdout unless `--out`) |
| Health | `tsk doctor` |

## Rules

- Always pass `--json` and parse it. Do not scrape the table output.
- Plain `tsk add "Title"` creates an inbox task. Use `--todo` (or a due/scheduled/priority/wait) when the task is already decided, and `tsk triage` for inbox items.
- Add with `--key <ticket|pr|thread>` whenever one exists. The same key returns the existing task with `existed: true` instead of a duplicate. Reuse it as the ref later.
- Pipe long or multi-line text through stdin instead of quoting it: a heredoc with a quoted delimiter (`tsk log <ref> - <<'EOF'`) or `printf '%s\n' "$text" | tsk log <ref> -`. `-` works for `log`, `add --body`, `note --append`, `note --set` and `view save -q -`; empty stdin is an error. Multi-line log text stays one entry. `note --set` replaces the whole body, so prefer `--append` unless asked.
- Never edit task files by hand. Use `tsk log`, `tsk wait`, `tsk dep`, `tsk edit`. Body changes go through `tsk note <ref> --append -` (or `--set -` when told to replace).
- After doing work on a task, run `tsk log <ref> "what happened" [--ref url]`.
- Waiting on someone or something? Use `tsk wait` (with `--until` for the follow-up date), or `tsk park` when there is no date. Do not leave a note-to-self. Waiting and blocked tasks stay in lists (one-word `state` column; `--wide` adds the detail) but rank below actionable ones; use `next --actionable` to leave them out. Clearing the last wait puts a waiting task back to `todo`.
- Only snoozed (future `until`) tasks are hidden from `next`/`today`/`week`; inbox tasks are listed like any open task (state `inbox`). Tasks scheduled in the future are left out of `next` (`next --all` has them). Bare `tsk` is `tsk ls`: every open task, snoozed and future-scheduled included, no hidden footer. A task you cannot find in `next` is probably snoozed: run `tsk why <ref>` or `tsk ls -q hidden` before recreating it.
- Ranking is lexicographic: scheduled/due today or earlier (or a wait to check) first, then priority (high > med > none > low), then more open dependents (blockers rise), then most recently updated (latest log entry or created), then id. Waiting and blocked tasks always sort below every actionable one. Inbox tasks rank like any other. `next --explain` lists the keys that apply (`scheduled 3d late, priority high, blocks 2, updated 2d ago`).
- Tables show relative dates (`0d`, `-3d`, `1w`, `2m`, `1y`); JSON is always ISO. Use `--abs` for ISO in tables.
- Context filters every list and `status`, but lookup by id or key ignores it. A task missing from a list may be in another context: check `tsk ctx` and `--ctx all`. Tasks without a context show everywhere. New tasks get the current context.
- Query fields: `id key status priority project tag context due scheduled created done title until`; operators `: = < <= > >= ~`; flags `waiting blocked hidden overdue done open inbox`; `and or not ( )`; quote values with spaces. Without `status`/`done`/`open` only open tasks match. A bad query exits 1 with `query: ...`.
- Never run `tsk import --write` or `tsk render --out <real Backlog.md>` unless the user says so. `tsk import` without `--write` is a safe dry run (`--write` always creates new files under `Tsk/`, never edits the source note); render to `/tmp/...` to preview.
- `tsk done` reports `unblocked` (tasks freed by this completion) and `next` (the new occurrence of a recurring task, new id). Tell the user about both.
- Links: every ticket, PR, Teams thread, doc and report path in a task body, log line, widget or chat is a markdown link, never plain text or backticks. Jira `[VMCP-3097](https://veeam-vdc.atlassian.net/browse/VMCP-3097)`, PRs `[earn#453](https://github.com/Veeam-VDC/earn/pull/453)`, Teams as `[thread](msteams://...)` (bare URLs don't auto-link), local files `[name](file:///abs/path)`. Logs are append-only, so write the links into the `tsk log` text at write time (`--ref` alone isn't enough); fixing a body later is `tsk note --set`, fixing a log line isn't possible.
- Do not run commands against a real task dir in tests or demos; set `TSK_VAULT` (or `TSK_DIR`, the `Tsk/` root) plus `XDG_CONFIG_HOME` and `TSK_CONTEXT` to temp values, and `TSK_NOW=YYYY-MM-DD` to pin the date.

## Conventions

- Every wait gets a check date: `tsk wait <ref> "who" --until <date>` (usually the next working day). A wait with no `--until` stays until someone clears it, so use that only for truly open-ended waits (a decision with no date).
- Blocked on a decision or on someone else's work: make one task for the thing (`tsk add "Decision on X" --todo --key x-decision --wait "decision on X"`) and `tsk dep <other> --on x-decision` for each blocked task. `tsk done x-decision` then reports what it unblocked. Don't copy the same wait onto five tasks.
- Use subtasks (`--parent`) for the steps of one piece of work; a task has one parent. A parent never blocks or hides its children, and `tsk done` on it only warns about open children. Don't copy the parent's wait onto the children: wait on the parent or on the one step that really waits.
- One task per thing. Two lines that point at the same note, ticket or thread are one task: search by key (`tsk show <key>`, `tsk ls -q 'key:<key>'`) before adding, and use `--key`.
- Schedule by day, not by wording: "today" is `--scheduled today`, "tomorrow" is `--scheduled tomorrow`, a later day is `--scheduled <date>`. Moving work to tomorrow is `tsk move <ref> --scheduled tomorrow`.
- Set a context when adding: `--ctx work` or `--ctx personal` (finance, family, errands and house are personal). A task with no context shows in every context.
- Nice-to-haves get `--priority low`; leave priority unset otherwise. Use `high` only when asked.
- Keep the state true, right when it changes, not at the end of the day: starting work is `tsk start` (doing), waiting on someone is `tsk wait --until`, needing another task first is `tsk dep`, triaged inbox items get a real state, finished is `tsk done`, abandoned is `tsk drop`. Run the matching command first, then `tsk log`. In a planning pass, sweep for stale states (doing with nothing active, todo that is really waiting) and fix what you can tell.
- After doing or checking something on a task, `tsk log <ref> "..."` (stdin for long text). Log what you found, not just that you looked.
- Done is the user's call for decisions and for anything that needs their action. If you mark something done prematurely, `tsk reopen <ref>` undoes it.
- In widgets and chat, refer to tasks as `#<id> <title>` so a tick or a message maps to the right task. Single task detail: `tsk show <ref>`.
- Never leave `TSK_DIR` exported in a shell: it overrides the vault for every command. To use the real vault from a shell that has it set, run `env -u TSK_DIR tsk ...`.
- The code is at `/Users/meain/dev/src/tsk` (GitHub `meain/tsk`, private). Don't edit it inline: hand changes to a Dashy agent in that repo. This skill's source of truth is `skills/tsk/SKILL.md` in that repo; after it changes, copy it to `~/.claude/skills/tsk/SKILL.md`.

## Suggest improvements

While working with the user, recommend improvements to the tsk CLI and to the user's skills (this one and any planner skill) when you hit friction: a missing flag, awkward output, a rule that kept being corrected. Make it a short suggestion at a natural pause, and ask before changing anything.

## Vocabulary

- Status (stored): `inbox`, `todo`, `doing`, `waiting`, `done`, `dropped`. `waiting` is also true when the task has an open wait; `blocked` and `hidden` are computed booleans in JSON, plus `score` and `ranking` on listed items.
- Dates: `today`, `tomorrow`, `+3d`, `+2w`, `+1m`, `mon`..`sun` (next one after today), `eow`, `eom`, `YYYY-MM-DD`, `none` to clear. Weeks start Monday.
- Priority: `high` > `med` > unset > `low` (unset by default).
- Refs: a numeric id (`42`) or any key (`PROJ-123`). Ids are unique but a recurring task gets a new id each cycle, so prefer keys.
- Exit codes: non-zero on any error (for example `no task matches "X"`); `tsk doctor` is non-zero when it finds errors.

## Examples

```
tsk add "Review PR #42" --key gh/pr/42 --wait "review from Alex" --until +3d --json
tsk log gh/pr/42 "pinged in chat" --json
tsk done PROJ-123 --json        # {"done":[...],"unblocked":[...],"next":null}
tsk next --json                 # {"items":[...],"hidden":{"snoozed":1,"blocked":0,"waiting":0}}
tsk next --explain              # why column: overdue 2d, priority high, blocks 2, updated 1d ago
tsk why 3                       # visible in default lists, ranked after actionable tasks
                                # blocked by #1 (Fix login bug): listed after actionable tasks
tsk status --line               # 2 inbox · 1 overdue · 3 today · 4 waiting (1 to check)
```
