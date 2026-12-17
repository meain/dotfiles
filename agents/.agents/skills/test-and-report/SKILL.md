---
name: test-and-report
description: >
  Test the given thing yourself (a change, feature, fix, script, endpoint, UI, deployment, anything) by actually
  running it, then write a report with proofs the user can verify on their own: exact commands, raw output,
  screenshots, logs, with an honest verified / not verified table. Works in any project; has a section for Dashy UI work.
  Triggers: /test-and-report, "test it and make a report", "verify it and give me proof",
  "create a report with screenshots to review the implementation", "check it works and show me".
---

# Test the given thing and write a verifiable report

The argument names what to test. If it is vague, infer it from the conversation and the working tree (recent commits, diff);
ask only if two readings would test different things.

The goal is evidence the thing works in reality, and an honest list of what you could not check. A report that says
"works" without proof the user can re-check is worthless.

## Test

- Plan first: list the claims to check (each behaviour, path, edge case, failure case). These become the report rows.
- Run the real thing, not only its unit tests. Build/unit tests are a baseline, not proof of behaviour.
- Test the behaviour, not only the look: real inputs, real keys, real requests. Exercise the happy path, each
  alternative path, and at least one edge (empty input, large input, failure, repeat run).
- Include a control: when something fails, check a known-good case to tell a broken harness from a broken feature.
- Capture proof as you go, don't reconstruct it afterwards:
  - commands exactly as run, with their raw output (trim only the irrelevant middle, say so)
  - screenshots for anything visual (open them to check they show what you claim)
  - log lines, response bodies, file contents, exit codes, timestamps
  - before/after when the change fixes something: show the failure first, then the pass
- Keep scratch files in `/tmp`. Use cheap resources (small models, dev/test environments). Never touch production or the
  user's live state to test; use a separate instance, sandbox or copy.
- If a fix is needed, make it, rerun, and report both runs.

## Report

Write one light-mode HTML page to `<project>/.martifacts/<topic>-report.html` (create `.martifacts` if missing), with
images and captured output files next to it in `<topic>-report/`. Don't commit them. Give the path in chat; don't open it.
If a similar `*-report.html` already exists in `.martifacts`, model the styling on it.
The report describes the final version only. Bugs you hit and fixed on the way, before/after screenshots of them, and
"found and fixed" notes stay out of the file (mention them in chat if useful). Rerun the checks on the fixed version and
show only those results. The exception is when the user asked for a fix, where before/after is the point.

Keep it short and scannable:

- Title and one line: what was tested, the version/commit, the date.
- Verdict line at the top: how many checks verified, how many not.
- Verified and not verified: a table, each row a check with `verified (how)` or `not verified (why)`, and a link to its
  proof below. Never mark something verified that you only built, read or unit-tested.
- Evidence: one panel per check, each with the exact command (copyable), its raw output or screenshot, and a one-line
  caption saying what to look at.
- Anything the thing sent or received, if relevant (payloads, messages, requests).
- Known gaps, including limits found while testing.
- Reproduce it yourself: the shortest concrete steps (commands or clicks) so the user can confirm any row without you.

## Finish

- Say in the chat summary what the report does not cover, not just in the file.
- Mention anything left running (servers, instances) so the user can stop it; don't stop what you didn't start.
- Commit any fixes you made along the way as small separate commits, with docs updated, following the project's VCS rules.

## Dashy projects

When the thing is a Dashy (macOS app) change, also do this:

- Run unit tests and snapshots first: `make test`, and `make snapshot SCENE=<scene>` (add a scene in `Snapshot.swift` and
  `Fixtures.swift` if none shows the change; list it in `Makefile` SCENES, the README and
  `docs/agents/testing-and-debugging.md`). Open the PNGs with Read.
- Use the Debug instance, never the user's primary Dashy: `make debug-open` (`dangerouslyDisableSandbox: true`).
  It does nothing when a debug instance is already running, so after a rebuild kill only that process
  (`pgrep -f 'Dashy Debug.app/Contents/MacOS/dashy'`) and run it again. Never quit or relaunch the primary.
- Use the freshly built CLI: `DASHY_DEBUG=1 .build/debug/dashy-cli debug ...` (the one on PATH can be older and lacks `debug`).
- Cheap live agent to test on: `DASHY_DEBUG=1 .build/debug/dashy-cli new "say hi" --project <repo> --model haiku --wait`.
  The debug instance keeps its own data, so old agents are there too.
- Drive it: `debug shot OUT.png` (then Read it), `debug click X Y` (pixels of the shot), `debug key escape|return|delete|cmd+return|...`,
  `debug type TEXT`, `debug windows`. The reply names the first responder, so check it is the field you mean.
- To type into an agent's composer: click its card, `debug key return` (cursor into the composer), then `debug type`.
- It cannot drive native menus, popovers, drags, scrolling or hover. Mark those rows `not verified` with that reason.
- If a key does nothing, check where it went (first responder in the reply) and whether a bare-key handler took it
  (`KeyRouter`). A control test with a normal message separates harness from feature.
- Tell the user the Debug instance is still running and to quit it when done; don't quit it unless asked.
