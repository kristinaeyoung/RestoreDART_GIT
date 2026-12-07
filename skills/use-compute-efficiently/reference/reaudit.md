# Re-running the usage audit

Use this to repeat the audit or compare against an earlier one. Last run
7 Nov 2026, about 40 tool calls. Run it in a fresh session in "Working
with Claude" (that project holds the metered frames). Opus 5.5 at medium
is enough for steps 1–5; step 6 (interpretation) benefits from high.

## Access limits that shape the method

- `host.query()` (repl only) is hard-scoped to the current project. It
  gives exact tokens, `total_cost`, `aux_cost`, `model`, `effort` and
  `token_class_usage` (per-class tokens, cost and credits), but only for
  this project.
- `host.frames(project_id="all")` reaches every project's transcripts.
  It does not give model, effort, cost or project names.
- The metadata SQLite is not mounted; a grant on `~/.claude-science` is
  refused. Do not retry.
- The repl kernel cannot read host grants. Files from
  `/media/bem/data/claude` must be read in `python`/`bash` and passed
  through `handoff/`.
- A grant listed by `list_host_grants` can still be missing from a new
  sandbox. Call `request_host_access` again for the same path; it mounts
  for kernels started afterwards.

## Step 1 — transcripts (repl, background cell)

Message `content` arrives as a Python-repr string. Parse it with
`ast.literal_eval` before counting blocks; regex on the raw string
undercounts tool inputs by ~10×.

```python
import json, os, re, ast, collections
os.makedirs("handoff", exist_ok=True)
frames = host.frames(project_id="all", roots_only=False, max_results=500)["frames"]
stats = {}
for f in frames:
    msgs, off = [], 0
    while True:
        d = host.frames(frame_id=f["id"], max_results=500, offset=off)
        got = d.get("messages") or []; msgs += got
        if not d.get("truncated") or not got: break
        off += len(got)
    run = ctx = n_asst = 0; tools, per_turn, bch = collections.Counter(), collections.Counter(), collections.Counter()
    for m in msgs:
        c = m["content"]
        if isinstance(c, str):
            try: c = ast.literal_eval(c)
            except Exception: c = [{"type": "text", "text": c}]
        blocks = c if isinstance(c, list) else [{"type": "text", "text": str(c)}]
        run += len(json.dumps(blocks))
        for b in blocks:
            if isinstance(b, dict): bch[f'{m["role"]}|{b.get("type")}'] += len(json.dumps(b))
        if m["role"] == "assistant":
            n_asst += 1; ctx += run
            tu = [b for b in blocks if isinstance(b, dict) and b.get("type") == "tool_use"]
            if tu: per_turn[len(tu)] += 1
            for b in tu: tools[b["name"]] += 1
    stats[f["id"]] = dict(project_id=f["project_id"], name=f["name"], created=f["created_at"],
        parent=f["parent_frame_id"], n_messages=len(msgs), n_assistant=n_asst, ctx_proxy=ctx,
        final_chars=run, tools=dict(tools), per_turn=dict(per_turn), bchars=dict(bch))
json.dump(stats, open("handoff/frame_stats.json", "w"))
json.dump(host.query("SELECT * FROM frames"), open("handoff/known_frames.json", "w"), default=str)
```

Took 2 s for 78 frames and 18,816 messages. Also count `host.llm(`,
`host.delegate(` and `Rscript` in tool inputs. Skill text loaded into a
session also contains those strings, so confirm real calls with
`host.frames(pattern=...)` and read the snippets.

## Step 2 — per-model rates (python)

For each metered frame and each main class (`assistant_prose`,
`tool_calls`, `thinking`), build the rows `[input − cache_read,
cache_read, output]`. Fit dollars and credits per model with
`scipy.optimize.nnls`. A clean model fits to under 1%. A worse fit
(e.g. Opus 5.5 at 14%) means some sessions switched model partway:
compare each class's credits with the Opus 5 rate × the expected ratio
and use the pure classes. Expected on 7 Nov: credits 1 / 0.80 / 0.40 /
0.02 and dollars 1 / 0.63 / 0.60 / 0.02 for Opus 5 / Opus 5.5 /
Sonnet 5.5 / Haiku 5.5. Check whether new models or changed rates
appear.

## Step 3 — model the unmetered sessions (python)

- Uncached input = median (uncached ÷ turns) on metered frames ×
  turns (~3.7k tokens per turn).
- Total input = least squares on `[turns, ctx_proxy]`.
- Output = least squares on `[turns, assistant characters]` (thinking +
  text + tool_use block characters).
- Price the components at Opus 5 rates, then multiply by the model
  ratio. Unmetered model is unknown: assume the session model current in
  that period, and report the sensitivity (all Opus 5, all Sonnet 5.5).
- Validate leave-one-out against rate-normalised metered values. 7 Nov:
  14% (dollars) and 15% (credits) median error. Re-fit every time; never
  reuse coefficients.
- Calibration covers at most ~90 turns. Long sessions are extrapolations;
  the dollar exponent from modelled sessions (1.69) overstates the
  metered one (1.33).

## Step 4 — project names (repl)

The frame list gives only `project_id`. Map the ids already named in the
previous audit's CSV. For new ids, count host paths
(`/media/bem/data/X`, `/home/bem/Documents/X`) across the project's
messages; the most frequent path names the project.

## Step 5 — work type (python, host.llm)

Build one prompt per session from its name, `task_summary`, all real
user messages (truncated to ~2,000 characters) and the top tool counts.
Send them as one batch: `host.llm([{"prompt": p, "max_tokens": 200} for
p in prompts])`, with options inside each dict. 78 sessions took 14 s.
Keep the primary category (plumbing, code, statistics, writing, skills
and meta, literature). Discard any "needs Opus" judgement: Haiku said no
or partly for all 78. Spot-check about 12 labels.

## Step 6 — compare and report

Report against the previous `audit_*.md`:
- dollars and credits, in total and by project;
- share in sessions over 100 turns;
- single-call share of tool-using turns;
- `host.llm` and real `host.delegate` calls, and sub-agent frames;
- `Rscript` split by purpose (script run, test/check, render, inline
  probe) against `r` kernel calls;
- model and effort of the metered frames against each model's documented
  default;
- output per visible character (the effort signal);
- spend by work type;
- skill sizes (SKILL.md and `reference/`).

Split periods at the previous audit itself: the audited sessions at
their audited length make the "before" group, and everything else plus
growth makes "since". Save the report, figure and CSVs to
`/media/bem/data/claude/claude_usage_analysis_YYYY-MM-DD/`, then add
`reference/audit_YYYY-MM-DD.md` here.
