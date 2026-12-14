Goal: make a session record and a push mandatory for every action that changes this repo,
by updating CLAUDE.md. Documentation only: no code, scripts or Scientific Rules change.

1. Confirm the branch is bug-fixes (not master) and pull from origin.

2. Edit CLAUDE.md. Near the top, add a section "Session record and push (mandatory)"
   stating:
   - Any session that changes code, documentation, figures or outputs must write
     SESSION_LOG.md entries, newest first, with a dated heading:
     (a) at the start: goal, branch, HEAD commit, and the open items from next_steps.md;
     (b) whenever something fails or the plan changes;
     (c) at the end: what changed and why, the commits made, scripts run, outputs
         regenerated, checks run with their results, parameters at a bound, and
         decisions left for the PI.
     Commit and push after each entry.
   - Push after every group of commits. Never end a session with unpushed commits. If a
     push fails, record it in SESSION_LOG.md and stop.
   - Save each prompt verbatim as logs/prompts/YYYY-MM-DD_<short-name>.md and commit it.
   - out/ and review/ are gitignored, so commit the report, tables and figures that a
     reviewer needs (force-add them), each with a .meta.json beside it: run time, commit
     hash of the code that produced it, script, inputs, notes.
   - Read-only sessions need no log entry.
   - Never print what you will commit to the terminal in place of committing it. The
     PI reviews from GitHub, not the terminal.
   - State that bug-fixes is the working branch and that master is out of date.

3. Replace the blocking "Session Continuity" rule. At the start, read next_steps.md and
   the newest SESSION_LOG.md entry, record the open items in the start entry, and
   proceed. Stop only if the prompt asks for PI acknowledgement or a scientific
   judgment call comes up.

4. Under Rule 9, add one sentence: SESSION_LOG.md, logs/prompts/ and .meta.json files
   are documentation commits, kept separate from bug fixes.

5. Add a one-line pointer to the new section at the top of next_steps.md.

6. Do not merge to master or change the GitHub default branch; I will decide that
   separately.

7. Report the CLAUDE.md diff in the final SESSION_LOG entry.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-14_session-log-and-push-rule.md. Commit and push per CLAUDE.md.
