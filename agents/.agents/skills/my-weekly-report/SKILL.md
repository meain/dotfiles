---
name: my-weekly-report
description: >
  Generate a concise weekly status update in team format. "What I worked on"
  is built from the most recently completed Monday-Sunday week in the
  personal backlog archive (Backlog/Backlog.md, "## Before" section),
  cross-referenced with Jira, GitHub PRs, and Confluence edits from that same
  window, keeping only big ticket-level items. "What's next" comes strictly
  from my To Do tickets on the team's kanban board. Shows the draft in an
  inline Dashy widget with a plain-text copy button and an open-page button.
  Never opens the Confluence page, never posts anything.
  Triggers: /my-weekly-report, "my weekly update", "my weekly status",
  "generate my weekly", "write my weekly", "my weekly report"
---

# /my-weekly-report — Weekly Status Update Generator

Draft the weekly update in the team's format. Do not post or submit anything
anywhere; the user pastes the draft into Confluence themselves.

## Output format

```
## Abin Simon

**What I worked on:**
- On-call
- Pentest fixes:
  - [VMCP-1234](https://veeam-vdc.atlassian.net/browse/VMCP-1234): Short ticket name
  - [VMCP-1235](https://veeam-vdc.atlassian.net/browse/VMCP-1235): Short ticket name
- [DP-1111](https://veeam-vdc.atlassian.net/browse/DP-1111): Short ticket name

**What's next:**
- [DP-2222](https://veeam-vdc.atlassian.net/browse/DP-2222): Ticket name

**Blockers:** None
**Upcoming leaves:** None
**Unplanned leaves last week:** None
```

Layout rules (this is what pastes cleanly into the Confluence page template):

- Bullets sit directly under their bold label, with no blank line between.
- One blank line between sections.
- The last three lines (Blockers, Upcoming leaves, Unplanned leaves) stay together with single newlines, no blank lines between them.
- Group related tickets into one bullet with a sub-list (e.g. pentest fixes).
- The `## Abin Simon` heading is already on the Confluence page; keep it in the copy text, and tell the user to drop that first line if pasting under the existing heading.

## Content rules

- Reference work by Jira ticket, with its link, never PR links. Each link is followed by a short ticket name, because readers may not have Jira access. The pentest tickets have very long titles: shorten them to a few words.
- Never list both a ticket and its PRs for the same item. Ticket wins.
- Only big ticket-level items. Drop small things (dashboard exploration, tiny cleanups, dependency bumps, follow-ups, personal tasks) unless the week has nothing else.
- PR reviews: leave out entirely, unless there is nothing else to report. Then a single "PR reviews" bullet with no PR list.
- On weeks I was on-call, include a single "On-call" bullet, first in the list, with no detail on what was handled. Backlog lines like "Oncall ..." are the hint; if unsure, check the incident.io schedule or mention the assumption to the user.
- Short phrases, not sentences. Match `/Users/meain/.local/share/sbdb/InfraCloud/Weekly Updates Submitted/` style.
- Don't filter backlog items on the assumption they're personal when it's ambiguous (e.g. "Apply for leave"); skip only obviously personal ones (banking, health, shopping).
- Blockers / leaves default to "None" unless the backlog says otherwise.

## Critical: sandbox

Every command below that hits Jira, GitHub or Confluence fails with a TLS
certificate error under the default sandbox. Run those Bash calls with
`dangerouslyDisableSandbox: true`.

## Steps

### 1. Compute the reporting window

"What I worked on" covers the most recently completed Monday-Sunday week,
not the week in progress.

```bash
~/.agents/skills/my-weekly-report/scripts/last-week-backlog.sh
```

With no argument it returns last week. Pass `0` for the current week to date
only if the user asks. Check `date` first; the Monday-Sunday dates also feed
steps 2 and 3. Note macOS `date` is not GNU: compute the dates with
`date -v` or from the script's output header (e.g. "week of 2026-11-30" → Monday).

If every day comes back empty, the week may have been refiled into
`Backlog/Refiled/YYYY/MM/Backlog.md`: check there before assuming a light week.

### 2. Check GitHub PRs (to find the tickets behind them)

```bash
~/.agents/skills/my-weekly-report/scripts/pr-activity.sh "$start" "$end" $(cat ~/.config/datafiles/prs-repos)
```

Use `authored` PRs only to find which Jira tickets were worked on (keys are
usually in the title) and to confirm a ticket really moved. Do not put PR
links in the report. Ignore `reviewed` unless the week is otherwise empty.

### 3. Check Confluence for docs touched in the window

```bash
~/.agents/skills/my-weekly-report/scripts/confluence-updates.sh "$start" "$end"
```

Add a bullet only for a notable design doc or runbook created or heavily edited. The team's own weekly pages show up here; ignore those.

### 4. What's next: To Do tickets from the kanban board

The team moved from sprints to a kanban board. "What's next" is my tickets
sitting in To Do on that board, nothing else (not the backlog's Tomorrow or
Next Cycle sections, and not In Progress tickets unless the user asks).

```bash
~/.agents/skills/my-weekly-report/scripts/kanban-tickets.sh
```

Returns a JSON array of To Do tickets across the DP and VMCP projects. One
bullet per ticket, with link and name. If the array is empty, write
"None in To Do" under What's next rather than inventing items.

### 5. Build the report

Synthesize steps 1 to 3 into the "What I worked on" bullets under the content
rules above. Look up ticket titles with `jira issue view KEY --plain` when you
don't have them, then shorten.

### 6. Show it in a Dashy inline widget

Do not write the report to a file, and do not use `pbcopy`. Load the tool
with ToolSearch `select:mcp__dashy__widget_show` if needed, then show a
widget with:

- Optionally a short markdown block with notes (assumptions, things left out). Skip it if there is nothing to say.
- A `buttons` block with a "Copy (plain text)" button: `copy` set to the full report text from the output format above, and **no `markdown: true`**. Markdown mode also puts rendered HTML and RTF on the clipboard, and Confluence pastes that with extra paragraph spacing and loose lists; plain text pastes correctly.
- An "Open Confluence page" button (`open` set to the page URL from step 7).

The `copy` limit is 4000 characters.

### 7. Find the team's Confluence page (link only)

```bash
~/.agents/skills/my-weekly-report/scripts/confluence-doc-link.sh
```

Prints the page title on line 1 and its plain URL on line 2. The page title's
date is the Sunday before the current week's Monday (week starting Monday
2026-08-10 → "Updates for week of 2026-08-09"). The script handles that.

**Never open the page** (no `open <url>`). Only put the URL on the widget's open
button. The Confluence page can't be converted to a live doc or edited from
the CLI; don't try, since it is shared with the whole team.

### 8. Final message

Brief: say the draft is in the widget, note any assumptions (on-call inferred
from the backlog, tickets guessed for items without one, empty To Do). Do not
repeat the report text in chat.

## Known gotchas

- **`gh search prs --state all` is invalid.** Omit `--state` to search every state (`gh pr list --state all` is fine).
- **`gh ... --jq EXPR` takes exactly one argument.** For variables, pipe into real `jq --arg`.
- **A PR's `updatedAt` doesn't prove my activity is recent.** Check `reviews`/`comments` authored by me.
- **Every jira/gh/confluence call fails under the sandbox** with a TLS error; that's the sandbox, not a bug.
- **Dashy widget copy buttons with `markdown: true`** write plain text, HTML and RTF to the clipboard. Confluence prefers the rich flavours, which breaks the page template's spacing. Use plain `copy`.
- **No active sprint is normal now.** Sprint tooling (`jira sprint list`) is obsolete for this report.
