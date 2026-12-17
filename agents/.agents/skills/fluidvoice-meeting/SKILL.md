---
name: fluidvoice-meeting
description: >
  Pull a meeting or interview transcript recorded by FluidVoice using the `,fluidvoice-meeting` script.
  Triggers: /fluidvoice-meeting, "get the transcript", "pull the transcript from fluidvoice",
  "the meeting is over", "transcript of my last meeting/interview", "what was said in the meeting with <name>"
---

# /fluidvoice-meeting -- Get a meeting transcript

`,fluidvoice-meeting` (in `~/.local/bin/macos/`, on PATH) prints transcripts of meetings FluidVoice recorded on this Mac. Output goes to stdout, with `# <title> (<startedAt>)` as the first line, then `Speaker: text` lines.

```
,fluidvoice-meeting             # latest meeting transcript
,fluidvoice-meeting -t          # latest, with [mm:ss] timestamps
,fluidvoice-meeting -l          # list meetings, newest first (startedAt, id, title)
,fluidvoice-meeting Gokul       # newest meeting whose title or id contains "Gokul"
,fluidvoice-meeting -t Aravind  # timestamps plus a title match (flags go first)
,fluidvoice-meeting CDDC886E    # match by session id
```

## Steps

- Run `,fluidvoice-meeting -l` first when the meeting is not obviously the latest, and pick by title or id. Flags always go before the match text.
- Redirect long transcripts to a dated temp file (`$TMPDIR/fv/<name>-YYYY-MM-DD.txt`) and read from there; a one-hour meeting is about 40 KB.
- Use `-t` when you need to point at a moment or quote with a time.
- Speech-to-text output has misheard words and missing punctuation. Read for meaning and don't copy transcription errors into notes, feedback or tickets.
- The transcript is private. Keep it in `$TMPDIR`, don't send it anywhere, and don't paste it whole into vault notes; summarise or quote the relevant lines.
- For an interview, use it to fill the candidate note's Notes and Feedback sections (`InfraCloud/Interviews/<Name>.md`) only when asked.
