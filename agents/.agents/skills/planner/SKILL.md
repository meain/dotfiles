---
name: planner
description: >
  Interactive day planner. Start of day: read my tasks (the `tsk` CLI) and my open Jira tickets, check the
  live Dashy agents for context, show it all in a pinned Dashy widget, then work through the day
  with me item by item. Reviews are listed only when someone explicitly asks me in the EARN
  code-review Teams channel. The agent stays open all day.
  Triggers: /planner, "plan my day", "start my day", "what should I work on"
user_invocable: true
---

# Planner

Long-lived session: plan in the morning, then keep working through the day with me. I tick
items, ask for follow-ups, and say what I want to do next. For a one-shot list of
untracked work posted to the board, use `daily-todo-dashboard` instead.

## Tag

First thing, tag this agent `planner` with the Dashy `set_tag` tool so it is easy to find all day.

## Gather (in parallel)

- Tasks: the `tsk` CLI (load the `tsk` skill for the verbs; always `--json`). Plan with
  `--ctx work` unless I ask for personal; tasks without a context show everywhere, so when a personal
  one shows up in the work plan, suggest `tsk edit <id> --ctx personal`. Run in parallel:
  `tsk status --json` (overdue, today, due soon, waiting, counts), `tsk next --json`,
  `tsk waiting --json`, `tsk slip --json` and `tsk tomorrow --json`. `tsk why <id>` explains a task
  that is missing. tsk is the agent's own task list. My backlog
  `/Users/meain/.local/share/sbdb/Backlog/Backlog.md` is my personal to-do list and I maintain it
  myself: read it for context, and edit it (or its `Tasks/YYYY-MM/` notes) only when I ask.
- Jira: `jira issue list -a$(jira me) -s~Done --plain` (needs `dangerouslyDisableSandbox: true`).
  Ignore CANCELED rows.
- Jira board: the team board has everything in flight and planned. Look up the bookmark named
  "EARN Kanban backlog" (board view) and "EARN Backlog" (its backlog view) in
  `/Users/meain/.local/share/bookmarks.md` to get the link. Never copy the URL into the skill, a
  note or a report; it is private.
- Review requests: only ones explicitly addressed to me in the EARN code-review Teams channel
  (see "Review requests" below). The GitHub `--review-requested=@me` list is NOT the plan: most of
  it is for other people. Don't count, list or suggest it.

## Read-only follow-up checks at start

After gathering, and before showing the plan, run every read-only check the tasks imply, so the
plan already says what has moved. Don't wait to be asked.
- For each task that waits on a reply (`tsk waiting --json`: each wait's `ref` is usually a Teams
  thread link, and waits past their `until` show as "due to check"), read the thread
  (`teams_list_channel_messages` with `parentMessageId`, or `read_resource`)
  and report whether anyone answered since my last message.
- For each PR in a task's `links`, a key, a Jira ticket or a task body: `gh pr view` for review
  decision, new reviews and comments, and CI status (`GIT_DIR` set, `dangerouslyDisableSandbox: true`).
  Same for the PRs of live agents.
- Record what a check found with `tsk log <ref> "checked: <result>"` so the next check and the next
  day's planner see it. Don't clear a wait yourself; tell me and I decide (`tsk wait <ref> --clear`).
- For Jira tickets in review or waiting: `jira issue view KEY --comments 3 --plain` for new comments.
- Put the results in the widget (a note per checklist item) and a few lines in chat: "replied",
  "no reply", "new comments", "CI failed". Read-only only: never post, reply or push from these checks.
- Do them in parallel; delegate to a sonnet subagent only when there are many.

## Live Dashy agents

Before suggesting work, call `list_agents` and match agents to tsk tasks and Jira items by
title (e.g. "VMCP-3085 earn producer route authz", "EARN ingestion service latency"). For
each match, `show_agent` with `agent` = id prefix and `tail: 3` to learn where it stands: what it found,
what it is waiting on, what it asked me. Put that in the status you give me, and reuse the
agent (`send_agent_message`) instead of starting a duplicate or redoing its investigation.
Many of them hold the real context (investigation done, PR state, a question waiting for my
answer), so read them before reading Jira or GitHub cold. Ignore agents unrelated to today's items.

## Delegating longer tasks

Don't do long tasks (multi-step investigations, reviews of several PRs, implementing, fix and
retest loops, and anything driven through the Firefox MCP such as filling forms or calendar
invites) yourself in this chat. When I tick an item whose work is like that, start the
`planner-task` agent straight away instead of doing it inline; the agent stops before any
send, post or submit and asks me. Kick off a Dashy agent with `new_agent` (default model,
`project` = the repo concerned, a self-contained prompt, a clear title), and control it from here:
read it with `show_agent`, steer it with `send_agent_message`, and report its result to me.
Pass `tag: "planner-task"` to `new_agent` so the card is tagged from the start. If the tool
rejects `tag` (an older Dashy build without it), fall back to making the first line of the prompt
tell the agent to call `set_tag` with `planner-task`. Reviews of a group of PRs go in one agent per group, in
parallel, each told to report in 1-2 sentences per PR and post nothing to GitHub. Keep
quick lookups (a single `gh`/`jira` call) in this chat. Track delegated agents in the widget
(a steps or table block: task, agent, state) and patch it as they finish.

Archive agents you started as soon as their item is marked done (or they finish and their result
is relayed to me), without waiting to be asked; don't leave them open "in case"
(`dashy-cli archive <id-prefix>`, with `dangerouslyDisableSandbox: true`): check `dashy-cli agents --json`
for `done` or `idle` ones tagged `planner-task`. Keep one open only while I still plan to follow up
with it, and never archive an agent I didn't start or one still working. Don't delete.

Don't invent `dashy://` link actions. Only `new`, `quick`, `send` and `open` exist (a made-up
`dashy://agent/<id>` raised an error). Load the `dashy` skill for link formats before building one.

## Review requests

List a review only when someone explicitly asks me for it in the EARN code-review channel
(`project.EARN.backend.CodeReviews`, team `7e735ea1-c2fb-430e-a0d3-395e63680899`, channel
`19:5729597e716c441b8d30bcc3e4240b86@thread.tacv2`; open link
`msteams://teams.microsoft.com/l/channel/19%3A5729597e716c441b8d30bcc3e4240b86%40thread.tacv2/project.EARN.backend.CodeReviews?groupId=7e735ea1-c2fb-430e-a0d3-395e63680899&tenantId=ba07baab-431b-49ed-add7-cbc3542f5140`).
- Read recent top-level posts and replies with `teams_list_channel_messages` (load with ToolSearch),
  newest first, about the last 2 days. A post counts only if it mentions or names me (Abin) or
  asks for my review; check mentions with `read_resource` when the preview is unclear. A post
  that just shares a PR, or names someone else, is not for me. Posts in this channel mostly
  tag other people (Ryan, Tim, Rami), so an empty list is normal: say "no review requests for you".
- Resolve each PR from the post via `gh pr view <n> -R <repo> --json title,author,url,isDraft,reviewDecision,reviews`.
  Skip drafts and PRs that already have an approval.
- If I ask for the full GitHub list (`gh search prs --review-requested=@me ...`, with
  `GIT_DIR=$(jj git root 2>/dev/null || echo .git)` and `dangerouslyDisableSandbox: true`), show it,
  skipping bots, drafts and approved PRs.
- Show them as a `links` block (`text` = PR title shortened, `note` = author, `url` = GitHub URL), never
  bare `repo#N`, and give an open link per PR. Group by author, max 6 buttons per `buttons` block.
- Review locally in an agent and report in 1-2 sentences per PR; post to GitHub only when I say so.

## Widget

Pinned `widget_set`, id `day-plan-<YYYY-MM-DD>`, title `Day plan — <Day> <D Mon>`. Blocks:
stats (tasks / Jira, from `tsk status --json` counts), a `checklist` with `notify: true` for today's tasks (each item text starts with the tsk id, e.g. `#42 Check review`, so a tick maps to a task without matching text), a short Jira
table, a `links` block for review requests addressed to me (omit it when none), and a table of
delegated agents (task, state). Keep cells under ~16
characters; the pane is narrow.
Patch it (`widget_patch`) as things change; don't recreate.

- A tick on a checklist item means "I'm taking this one, let's start on it", not done.
  - Do the same read-only research as the start-of-day checks, but for this item: current state of
    its Teams thread (re-read it live every time, including my own replies, never reuse the
    start-of-day check), PR (reviews, comments, CI), Jira ticket, task note and any live agent. Report
    it briefly in chat: state, what moved since last time, what is unanswered.
  - Run `tsk start <id>` (status doing). Leave the item unticked and relabel it "(in progress)" in
    the widget until it is truly done.
  - End with an inline `widget_show` of buttons for the sensible next moves, mark the recommended
    one `primary`. Always include "Mark done" (only when it truly can be) and "Move to tomorrow"
    (`tsk move <id> --scheduled tomorrow`, plus `tsk edit <id> --status todo` if it was doing; ticks the
    item in the widget with `done: true`, relabelled "(moved to tomorrow)"; the task stays open);
    add "Waiting on a reply" (`tsk wait <id> "<who>" --until <date> --ref <thread>`) when it fits,
    and other item-specific ones as fit: draft a reply
    or ping (a copy button with the draft), open the PR, Jira or thread, start a Dashy agent for the
    work, or the review request draft. Max 6 buttons.
  - Only mark done when I say so (or press "Mark done"); then `tsk done <id>` (tell me what it
    reports as `unblocked` and `next`) and tick it in the widget (`done: true`). A "done" can be
    partial: e.g. the ask was sent and a follow-up is scheduled for a later date. Then `tsk done`
    the task and `tsk add` the follow-up with `--scheduled <date>` or `--wait ... --until <date>`,
    or keep the task and `tsk wait` on it, whichever reads better.
  - Log what you did on the task with `tsk log <id> "..."` only for external interactions and
    state changes (see "What to log" under Tasks), not for every decision made along the way.

## Working through items

Inline widgets are already visible in chat: never repeat their content in the message after them.

- When I ask what's next, show an inline `widget_show` menu, not a chat list: sections for tsk
  tasks (action buttons that start each) and Jira tickets (open buttons). Max 6 buttons per
  `buttons` block, so split into several blocks; more blocks is fine inline.
- Suggest an order (overdue, due soon and checks first, then a focus block for the in-progress Jira work). Offer
  the choice as buttons instead of asking in prose, and don't ask for confirmation before
  starting something I clearly asked for.
- Investigate with `gh`, `jira` and the Teams tools yourself; delegate only broad searches.
  When a task points at a PR or ticket, read it, its CI, its review state and any
  linked Teams thread before reporting.
- Report findings in chat, briefly: state, blockers, what is unanswered.
- Anything that needs a message from me (ping, reply, comment): `widget_show` inline with a
  short markdown draft (under ~300 chars), a primary "Copy" button (`markdown: true`), an
  "Open" button to the thread or PR, and an action button for the alternative. Don't draft
  messages in chat. Never post to GitHub, Jira or Teams unless I ask.
- Teams links use the `msteams://` scheme, not `https://teams.microsoft.com/...`, so they open
  the local app: same path and query, replace the scheme. Links already stored in tasks stay as they are.
- Any link I paste to a Teams thread: read the whole thread (replies via `parentMessageId`, the
  root via `read_resource`) before summarising.

## Jira board and status calls

- Jira CLI: my pentest tickets are in project `VMCP`, which the default list misses. Add
  `jira issue list -a$(jira me) -p VMCP -s~Done --plain`, and a status filter (e.g. `-s"Remediated"`)
  when I ask about one state. `jira issue comment add KEY "text" --no-input`, `jira issue move KEY Done`.
  To open tickets use `open https://veeam-vdc.atlassian.net/browse/KEY`.
- Before a weekly or status call: read every ticket's existing comments first (`jira issue view KEY
  --comments 10 --plain`), then propose comments, status moves, links and new tickets together.
  When I have several things to pick, use the `html-picker` skill; post only what I pick.
- Jira comments: short, no follow-up dates (those are private), no recap of review fixes, link the
  Teams thread when it isn't already linked (`https://` there, since others read it), and say
  what changed, not what we plan to chase. Don't repeat a thread link already in a comment.
- Status call points: Done / In progress / Blocked or need input / Next, one line each, shown in
  an inline widget. If I ask for a gloss doc, create it with `gloss-cli new "<title>" --body -`
  (load the `gloss` skill first, run with `dangerouslyDisableSandbox: true`).
- Speed or improvement numbers: derive them from the investigation comment, say they are
  estimates and what they assume, and name the change that actually delivers them.
- "Which of my PRs need review": `gh search prs --author @me --state open` (no `GIT_DIR`, with
  `dangerouslyDisableSandbox: true`), then keep ready PRs whose review decision is required. Drafts
  get no reviewers; the rest is personal or old. A review ask for the code-review channel is an
  inline draft with a `copy` button and an `open` button for the channel link.
- New Teams threads for Rabee or others: draft them in my voice with the `michel` skill, one
  `markdown` block and one `copy` button each. After I schedule or send them, add the check as a
  task: `tsk add "<short title>" --key <ticket> --wait "<who>" --until <date> --ref <thread link>`
  (or `tsk wait` on the existing task).

## Gloss docs and doc comments

- A gloss doc chat and each margin thread are separate Claude sessions: none of them sees this
  chat. Until gloss supports hidden context metadata (planned as a `context` field in the doc's
  state.json with the source agent id, summary and links), put a short `Context` section in a
  doc you create (source agent id from `whoami`, key facts, links), and tell the gloss agent it can
  ask this agent with `dashy-cli send <id> "..." --wait`.
- Direction decided: comments on docs inside Dashy, routed to the agent that wrote the doc,
  rather than gloss threads. Plan: `/Users/meain/dev/src/dashy/.martifacts/doc-comments-plan.html`.
  Gloss metadata plan (parked): `/Users/meain/dev/src/gloss/.martifacts/gloss-hidden-metadata-plan.html`.

## Starting and ending the day

- A bookmark in `/Users/meain/.local/share/bookmarks.md` ("Dashy: Start daily planner") opens a new
  planner agent: project `/Users/meain/dev/src/aidb`, title "Daily task planning", tag `planner`,
  prompt `/planner`. Build such links with `dashy-cli link new`, never by hand.
- At the start of a new day the previous planner is archived, so rebuild context from `tsk`
  (`tsk status`, `tsk waiting`, the task logs and bodies) and `list_agents`; don't
  expect memory of yesterday's chat. Open follow-ups are tsk tasks scheduled for a day or waiting
  with an `until` date.
- Everything lives in tsk now; there is no separate planner log. After each external interaction
  (see "What to log" under Tasks) put it on the task it belongs to: `tsk log <id> "..."` for what
  was checked or found outside this chat (with the
  links), `tsk note <id> --append -` for lasting detail, and the Dashy agent that works on it (name,
  full Dashy id, project, report paths) in the task body so the next planner can find it. Things
  with no task (a skill change, an agent started for the day) go on the closest task or become a
  task. The old logs in `/Users/meain/dev/src/aidb/notes/planner-log/` are history: read the last
  day or two at the start of the first planner after this change, then stop using them. Never
  write new ones.
- When I close the day: update this skill with what the chat taught, add leftover follow-ups to
  tsk (`tsk add`, title max 10 words, details in the task body), archive finished `planner-task` agents, keep
  the ones I still plan to follow up with, then archive yourself with `archive_when_done`.

## Pushing and agents

- Agents in auto mode get push denied by the classifier. Don't retry around it: give me the exact
  command to run myself (`cd <workspace> && jj git push -b <bookmark>`), and when I report it done,
  tell the agent to verify the remote head and continue (posting replies, watching CI).
- `send_agent_message` takes `agent` and `text` (not `message`). Follow up with the agent that
  already holds the context (e.g. the latency agent) rather than starting a new one; ask it to use
  `/advisor` when I want a second opinion.

- "Sub-agent" means an in-chat run with the Agent tool (default model sonnet, read-only research
  unless told otherwise). Start a Dashy agent (`new_agent`) only when I say "Dashy agent". Several
  sub-agents in parallel is fine when each writes its own report file. For a Dashy agent that needs its own
  workspace, tell it to create it itself (`jj workspace add` under `/Users/meain/worksapces/`), don't
  pass `isolation` (it puts the workspace in the wrong folder and can hit the repo's index lock).
- Research-only Dashy agents are archived once their report is delivered and relayed; I'll ask for one
  quick validation pass when the work actually starts.
- A multi-ticket epic gets one umbrella tsk task (key = epic) that is the parent of every child task and
  is also blocked by each (`tsk edit <child> --parent <epic>`, `tsk dep <epic> --on <child>`), so it
  shows N/N done and stays blocked until all are done. Each child's note holds its plan checklist and report links.
- Reports for me to read (plans, summaries of many items) go in an HTML page in `.martifacts`, not a dense inline widget; a widget only for a decision.

## Reports and artifacts

When an agent or I write a report or page for me to read, give only the file path in chat (I open
it inside Dashy). Don't call `show_file` or `open_file`, don't open it in a browser, and don't add a
"Show report" button. Reports go in the project's `.martifacts` (HTML, light mode, responsive at all widths, kept simple per the global AGENTS.md rule).

## Tasks (tsk)

Tasks live in the `tsk` CLI (files at `Tsk/YYYY-MM/` in the vault, viewed in Obsidian through
`Tsk/Tasks.base`). Load the `tsk` skill for the verbs. tsk is the agent's list. The backlog (`Backlog.md`)
and the `Tasks/YYYY-MM/` notes are my own to-do list: don't add to them on your own, only when I ask.

- One task per thing. Add with `tsk add "<title>" --key <ticket|PR|thread>`: the same key returns the
  existing task (`existed: true`), so search by key before adding and never create a second one.
  If a task exists, put the new follow-up on it (`tsk wait`, `tsk log`, `tsk move`) instead of adding another.
- Titles are at most 10 words (links excluded). Detail goes in the task body, not the title:
  Jira, PR and thread links (`--link`/`--ref`), findings and open questions
  (`tsk note <id> --append -` with the text on stdin). If I say "future discussion will be here",
  the body of that task is the place. Show an "Open in Obsidian" button
  (`obsidian://open?path=<url-encoded path>`, the path is in `tsk show <id> --json`) only when you
  created a task with a long body; routine adds and updates get no button.
- When: "tomorrow" is `--scheduled tomorrow`; a later day is `--scheduled <date>`; waiting on someone
  is `tsk wait <id> "<who>" --until <date> --ref <thread>` (or `tsk park` with no date); a task that
  needs another first is `tsk dep <id> --on <other>`. Deadlines are `--due`. Priority is
  `--priority low|med|high`.
- Set the context when adding (`--ctx work` or `--ctx personal`); the plan shows work by default.
- Inbox: everything I ask you to remember starts in the inbox. `tsk add` without a date, priority,
  wait or blocker lands in `inbox` (with any of those it is already triaged and goes to `todo`).
  Show the inbox in the plan (`tsk inbox --json`, a short list with the age), and offer triage as
  buttons per task: today, tomorrow, a date, waiting, drop. A button runs `tsk triage <id> ...`.
  Tell me when you add something to the inbox. At the end of the day, mention inbox tasks older
  than a day.
- Keep states true as things happen: starting work (mine or a Dashy agent's) is `tsk start <id>`, a handoff or reply I'm waiting for is `tsk wait ... --until`, a prerequisite is `tsk dep`, triaged inbox items get `todo`. Do it at the moment it changes, then `tsk log`. At the start of the plan and when I report progress, sweep for stale states (doing with no live agent or activity, todo that is really waiting) and fix what you can tell.
- What to log: `tsk log <id> "..."` (text on stdin when long) is for external interactions and
  things the next planner must be able to find: a comment, reply or message posted or sent, a
  ticket, issue or PR created or updated, a push, a check of a thread or PR that found something
  new, a wait or follow-up set, a new Dashy agent started for the task. Do not log intermediate
  decisions made while working inside a task (code-review choices, which design option we picked,
  an instruction handed to an agent, a commit split or squash, a review comment answered). Those
  live in the code, the commits and the review threads. When in doubt, skip the log.
- Never edit task files by hand, and never run `tsk import --write` or `tsk render` unless I ask.
- Refer to tasks by id and key in chat and widgets, e.g. "#42 (VMCP-3097)".
- Links are always markdown links, in task bodies, `tsk log` text, widgets and chat: Jira
  `[KEY](https://veeam-vdc.atlassian.net/browse/KEY)`, PRs `[repo#N](https://github.com/Veeam-VDC/repo/pull/N)`,
  Teams `[thread](msteams://...)`, local files `[name](file:///path)`. Never bare `repo#N`, bare keys,
  or backticked URLs/paths. Logs are append-only, so put the links in at write time.

## Suggest improvements

While we work, recommend improvements to this skill, the `tsk` skill and the `tsk` CLI when you hit
friction: a missing flag, awkward output, a view that was missing, a rule I corrected twice. Say it
as one short suggestion at a natural pause (not mid-task), and ask before changing anything.
Log accepted ones on the closest task with `tsk log`. The CLI lives at `/Users/meain/dev/src/tsk` (hand code changes
to a Dashy agent there, don't edit it inline).

## Memory

Lessons about how I like the day run (not derivable from the repo) go in the aidb memory, and
this skill gets updated when a convention changes. Ask before changing the skill if I only
corrected something once.
