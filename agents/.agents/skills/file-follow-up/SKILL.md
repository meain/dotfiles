---
name: file-follow-up
description: >
  File where the current work stands into a task note in the sbdb vault (append to the existing note for a
  backlog entry, or create the note and backlog line), so it can be picked up later from Dashy. Triggers:
  /file-follow-up, "file a follow-up", "follow up on this tomorrow", "park this", "save where we are",
  "add this to the task note", "link this thread in the task", "create or update a backlog task for this"
---

# /file-follow-up

Record the state of the current work in `/Users/meain/.local/share/sbdb` so it can be resumed later. Follow the `/vault` skill's conventions for the backlog and task notes.

## Find or create

- Search `Backlog/Backlog.md` and `Tasks/**` for a match on the Jira key, PR number or title words from the conversation.
- Match found: append to that note. If the backlog line has no note, create one and turn the line into `[[Tasks/YYYY-MM/<Name>]]`.
- No match: create `Tasks/YYYY-MM/<Name>.md` (month of the work) and a backlog line.
- Several matches: show them and ask.
- Name: `<KEY> <short what>` when there is a ticket, otherwise a short plain phrase. Spaces, not kebab-case.

## Backlog entry

- The line is the wiki-link plus the Jira link if any. Nothing else inline.
- Place it where the user says ("tomorrow" becomes the `### YYYY-MM-DD (Weekday)` section or the `### Tomorrow` section if that is what the file uses). Read the file's real headings first and keep dated sections in ascending order.
- Edit only that line; never rewrite the file.

## Note content

Keep it lean, only what was asked and what a cold start needs:

- First sentence: the follow-up condition and when ("once someone replies to my message, due 2026-12-04").
- Links, all as markdown links: ticket, PRs, threads (the original message and my reply as separate links).
- State of play: what was decided or asked, the options with the recommendation, who said what.
- Open question or next step.
- On a repeat run, append under a dated heading. Never rewrite earlier content.

## Continue in Dashy

Always end the note with this section, as short as possible:

- Get the agent id and title from the `whoami` tool.
- One line with the id and title.
- One line: if archived, `dashy-cli unarchive <id-prefix>`.
- One link built with `dashy-cli link send <id> "<continue prompt>"` that prefills the continue message. Never hand-write `dashy://` links. Run `dashy-cli` with `dangerouslyDisableSandbox: true`.
- Update an existing note's Dashy section instead of adding a second one.

## Rules

- Do exactly what was asked; no summaries, numbers or extra files.
- `dashy://` links stay in the vault. Never put them in PRs, tickets or committed files.
- Never reference `.mdocs` or `.mscripts` paths.
- Do not open the note. For a newly created note, show an "Open in Obsidian" button (`widget_show`, `open` button, URL `obsidian://open?path=<url-encoded absolute path>`). For an update, no button.
- Report the note path, what was added, and the backlog line placed.
