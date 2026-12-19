---
name: task-writing
description: Turn open work into atomic, well-labelled tasks a person can pick up cold, and file them in Todoist. Use this whenever the user asks to make, write, draft, capture or file todos, tasks, action items or a task list; asks "what should I do next" and wants it tracked; wants review comments, meeting notes, an outstanding-items list or a conversation's loose ends turned into tasks; or wants anything added to Todoist, even when they don't say "Todoist". Covers wording, splitting, labels (people, @low-energy, @claude), Eisenhower priorities and deadlines. Use alongside todoist-cli, which handles the mechanics of the `td` commands.
---

# Writing tasks for humans

A task is a message to a future, tired version of the user who has forgotten this conversation. It has to be picked up cold, in a minute, from a phone. Everything below follows from that.

## Workflow

1. **Gather the open work.** Read what the user points at: the conversation, review comments, an outstanding-items file, meeting notes. In a repository, look for files that already track work (e.g. a TODO list, an appendix of outstanding items) and treat their identifiers as metadata to carry along.
2. **Survey Todoist before writing anything** (read-only):
   - `td label list`: the labels that exist. Reuse them; people labels are usually lower-case first names (`@brendon`, `@felipe`, `@cesar`).
   - `td project list`: pick the matching project. Don't create projects or sections without asking.
   - `td task list --project "<name>"`: avoid duplicating tasks that are already filed. If one exists, propose an edit, not a new task.
3. **Draft** the tasks (format below) and show them to the user. Don't push yet.
4. **Push on approval.** Run one `--dry-run` first if anything about the command is uncertain, then create each task with `td task add`. Report what was created, with IDs, and anything skipped.

If the user explicitly says to push straight away, skip the approval step, but still survey first.

## Writing one task

**Title: one action, verb first, concrete object.** It should read as an instruction someone can start without opening anything.
- Good: "Add Howell (2023) to paper.bib and cite it in §10.3"
- Bad: "Howell", "Look into the Howell thing", "Section 10"

Keep titles under about 12 words. Put the reason and the detail in the description, not the title.

**Description: what someone needs to start and to stop.** Use short labelled lines, in this order, omitting any that don't apply:
```
Why: <one sentence; who asked or what it unblocks>
Where: <anchor; see below>
Change: <what is there now -> what it must become>
Done when: <an observable finish line>
Ref: <tracking IDs, e.g. T42, K14, issue #12>
```
"Done when" matters most. Without it a task never closes. Make it checkable: "the build has no undefined references", "Brendon has replied", "the figure shows 24 ruptures". Not "improve" or "look at".

**Anchor every task as precisely as the material allows.** The user must see where to work and what to change without searching. This matters most for papers and code, where "fix §7" costs ten minutes of searching before any work starts.
- **Text in a file:** give the path and line, the section, and a short quote of the current text (five to twelve words, copied exactly). Line numbers move when other edits land; the quote still finds the place. Example: `Where: sections/09-demonstration.tex:40 (§9.2), "that carry a non-zero rate of occurrence"`.
- **Figures:** give the figure file and the script that generates it, with the line of the label or setting to change, and the command that regenerates it.
- **Bibliography and citations:** give the bib file, the key (or the key to create), and the line where the citation goes.
- **Not in the repository** (e.g. an Overleaf comment, an email): say where it is ("Overleaf comment on §9.1 by Brendon") and quote enough to find it.
- **`Change:`** states the edit, not the topic: `"non-zero rate" (undefined) -> define it as an annual rate of occurrence above zero in the NSHM rupture set`. If the edit needs a decision first, say which decision, and make the decision its own task.

Find the anchors yourself before drafting: open the files and search for the passage. An anchor that you did not check is worse than none. If you cannot find the passage, say so on the `Where:` line.

**Atomic: one sitting, one outcome.** If a task would take more than about half a day, or has an "and" joining two outcomes, split it. If the pieces must happen in order, make the later ones sub-tasks of a parent (`--parent`) and give the parent the overall outcome. Don't split below what's worth tracking: "open the file" is not a task.

A reply or a question to a person is always its own task, even when it follows a decision. "Decide X and tell Brendon" is two tasks: the decision, then the message (labelled with the person). The same holds for any second action: if a title needs "and" to join two verbs ("Finish the list and restore the marker"), make two tasks, or a parent with two sub-tasks. Read each title before the draft goes out and check it for a second verb.

## Language: ASD-STE100 (Simplified Technical English)

Write titles and descriptions in ASD-STE100. Tasks are read quickly and often on a phone, and STE removes the ambiguity that makes a task need re-reading. Apply these rules:

- **Instructions are imperative and start with the verb:** "Define…", "Replace…", "Send…". The title is always one instruction.
- **One instruction per sentence.** Two actions need two sentences (or two tasks).
- **Short sentences:** at most 20 words in an instruction, at most 25 words in a descriptive sentence. Titles have at most 12 words: move qualifiers such as figure panels, file names and reasons to the description.
- **Active voice.** Write "Brendon approved the change", not "the change was approved".
- **Simple tenses only** (present, simple past, simple future). Do not use "-ing" verb forms, except in technical names ("rupture timing" is a name; "checking the build" is not allowed).
- **No modal hedges** such as "should", "could", "might" in instructions. Write the instruction, or write a separate question task.
- **Keep the articles** ("the", "a") and the small connecting words. Do not write telegraph style ("Fix fig labels") to save space.
- **One word for one thing.** Use the same technical name each time (e.g. always "jump location", not also "jump point" and "crossing point"), and use the user's own terms from the material.
- **No noun clusters of more than three words.** Write "the error in the jump location" before "jump location error estimate value".
- **Plain, approved-style words:** "use", "make", "find", "show", "examine", "do", "start". Avoid vague or idiomatic verbs ("look into", "sort out", "tackle", "flesh out") and phrasal verbs when a single verb exists ("remove", not "take out").

Technical names, file paths, quotes from the material and symbols stay exactly as they are; STE governs the words around them.

**Tracking IDs are metadata.** Put them on the `Ref:` line of the description. Use an ID as a label only if the user's Todoist already has labels of that kind; otherwise, labels per ID just clutter the label list.

## Labels

Use existing labels; don't invent new ones beyond those named here. Typical tasks carry one to three labels.

- **People:** add the person's label whenever the task involves them: waiting on them, asking them something, meeting them, or sending them something. This replaces any "waiting-on" label. Infer who is involved from the material (who wrote the comment, who owns the decision). If someone appears who has no label yet, mention it to the user, don't create one silently.
- **`@low-energy`:** tasks that can be finished easily in a short, low-focus slot: a single clear edit, a lookup, a quick reply, under about 30 minutes with no open questions. Create the label on first use if it doesn't exist, and say so.
- **`@claude`:** mechanical tasks Claude could do unattended from a chat or the command line. That covers rerunning a script, applying a specified edit, regenerating a figure, renaming, or checking references. Write these so they work as a prompt: the repository path, the exact files, what to change, and how to verify it. A task needing the user's judgement, a decision, a conversation or a login is not `@claude`.
- **Kind of work:** reuse an existing label when it fits clearly (e.g. `@edits`, `@references`, `@reading`, `@docs`, `@bug`). Skip it when nothing fits.

## Priority (Eisenhower)

| Priority | Meaning |
|---|---|
| `p1` | urgent and important |
| `p2` | important, not urgent |
| `p3` | urgent, not important |
| none (`p4`) | neither |

**Urgent means a real, inferable deadline is close.** That is the only source of urgency: a stated date, an external deadline (a reviewer response window, an abstract submission, a meeting where the item will be discussed). Without one, a task is not urgent, however much it matters.

**Important means it moves the user's actual goals forward**, e.g. it blocks a submission or someone else's work. Long-horizon work with no deadline, such as a paper in progress, tops out at `p2`. It only reaches `p1` when a deadline is attached (e.g. a reviewer's response is due).

## Dates

- **Never set a due date** (`--due`). The user schedules their day with due dates, so filling them in takes that tool away from them.
- **Set a deadline** (`--deadline YYYY-MM-DD`) only when one can be inferred from the material: a stated date, a submission or response deadline, a meeting date. Say where it came from on the `Why:` line. Don't guess deadlines from vague urgency ("soon", "asap"); ask instead.

## Draft format

Show the draft as a table so the user can approve or edit it quickly, followed by the descriptions:

| # | Title | Labels | Priority | Deadline |
|---|---|---|---|---|
| 1 | Add Howell (2023) to paper.bib and cite it in §10.3 | @references, @low-energy | p2 | – |

Then each task's description in full, numbered to match. End by naming the project (and section) they will go into and asking for approval. Mention any label you'd create, any person without a label, and any existing task you'd edit instead of duplicating.

## Pushing

```bash
td task add "Add Howell (2023) to paper.bib and cite it in §10.3" \
  --project "Multi-segment ruptures" \
  --labels "references,low-energy" \
  --priority p2 \
  --description "Why: BAB's open comment on §10.3
Where: paper.bib; sections/10-limitations.tex
Done when: §10.3 cites Howell and the build has no undefined citations
Ref: BAB summary, 4 Nov 2026"
```
- Labels go without the `@`, comma-separated.
- For sub-tasks, create the parent first, then pass its ID to `--parent id:<id>`.
- Use `--dry-run` once if quoting or a flag is in doubt.
- If a command fails, stop, report it, and don't retry blindly.

The `todoist-cli` skill has the full command reference.

## Worked example

Material: a co-author's note says "Fig. 10 labels are unreadable, and decide Euclidean vs along-strike error"; reviewer responses are due 2026-12-01.

Draft:
1. **Choose the error measure for the jump locations in Fig. 10.** Labels none; priority p1; deadline 2026-12-01.
   ```
   Why: Brendon asked for this choice. The reviewer response is due on 1 Dec.
   Where: sections/07-jumping-and-delay.tex:70 (§7.3), "The separation between the jump location inferred from the inversion"
   Change: three-dimensional distance -> along-strike distance, or keep it and give the reason in §7.3.
   Done when: §7.3 states the chosen measure and its reason.
   Ref: BAB comment on Fig. 10
   ```
2. **Send the chosen error measure to Brendon.** Labels `@brendon`, `@low-energy`; priority p1; deadline 2026-12-01; sub-task of 1.
   ```
   Why: Brendon must agree before the reviewer response.
   Where: email to Brendon, reply to his Fig. 10 comment.
   Done when: Brendon has replied.
   ```
3. **Replace the SRCMOD model IDs in the Fig. 10 panel titles with event names.** Labels `@claude`, `@low-energy`; priority p1; deadline 2026-12-01.
   ```
   Why: Brendon cannot read the labels.
   Where: analysis/scripts/jump_locations.py:174, the title f-string; figure figures/jump_locations.png.
   Change: "(d) s2016KUMAMO03ASAN" -> "(d) 2016 Kumamoto (Asano)". Regenerate with `just jump-locations && just figures`.
   Done when: panels (d) to (f) show event names and the build has no errors.
   Ref: BAB comment on Fig. 10
   ```

The decision, the message to Brendon and the mechanical fix are three tasks. Only the third is `@claude`. All three are p1 only because of the stated reviewer deadline. Each anchor names the file, the line and the current text.
