# Delegation in Claude Science

Read before the first `host.delegate` call in a session, or when a call
fails. Sources: the `host.delegate` docstring, the error text the host
returns, and BEM's sessions to 7 Nov 2026. No public Anthropic page
documents the Claude Science toggle; web searches return only Claude
Code material.

## Why it has not worked so far

Delegation is a per-session switch, and it has been off in every one of
BEM's sessions. With it off, every call raises:

> host.delegate(): delegation is turned off for this session. Turn it on
> under Delegation in the session options (the toggles icon next to the
> message box; on mobile, the + button), or use host.llm() for
> single-shot model calls.

There have been no sub-agent frames in any session to 7 Nov 2026. The
one real attempt, a manuscript review in ecohydro2, hit this error.
`host.capabilities()["delegate"]` is True even with the switch off, so
it does not tell you whether a call will succeed.

## Turn it on and verify

1. In the session, open the session options (the toggles icon next to
   the message box; on mobile, the + button) and switch **Delegation** on.
2. Verify in `repl` with a probe that costs a fraction of a cent:

```python
ids = host.list_models()                      # call once; pick a current Haiku-class id
haiku = next(m for m in ids if "haiku" in m)
try:
    r = host.delegate("Reply with the single word OK.", name="probe", model=haiku)
    print(r.get("status"), r.get("response"), r.get("frame_id"))
except RuntimeError as e:
    print("still off:", e)
print(host.delegation_stats())                # spawned_this_task should now be >= 1
```

3. Record the outcome in the project's context skill or handoff note if
   it differs from the "Verified behaviour" section below.

## Verified behaviour

Not yet confirmed (7 Nov 2026). In the audit session the switch was requested
partway through a turn, and the probe still failed within that same turn
(`spawned_this_task` 0). Session options may take effect only from the next user
message. If the probe still fails after the switch is on and a new message has been
sent, start a new session and switch Delegation on before its first message. Replace
this paragraph with the first confirmed result.

## Decide whether to delegate at all

A child is a full agent. It gets its own frame, context, kernel and
workspace; it pays its own system-prompt overhead every turn and is
billed as its own session. Its transcript never enters the parent's, so
the parent's context stays small.

| need | use |
|---|---|
| one completion per item: classify, extract, summarise text you already hold | `host.llm([...])` in `python`. No switch needed, Haiku-class by default; `model=host.reasoning_model()` gives Sonnet-class |
| independent multi-step subtasks that need tools (fetch, run code, read files) | `host.delegate([...])`, model pinned |
| a fresh-eyes review of a deliverable | `host.delegate` with an `output_schema`, model chosen for the judgement needed |
| anything needing this conversation's context or BEM's decisions | stay in the main session |

## Call pattern (repl only)

```python
schema = {"type": "object",
          "properties": {"summary": {"type": "string"}},
          "required": ["summary"]}
reqs = [{"task": f"Summarise the methods section of {{{{artifact:{vid}}}}} in 5 bullets.",
         "name": f"doc{i}", "model": haiku, "output_schema": schema,
         "context_summary": "Ecology manuscript; plain language; no speculation."}
        for i, vid in enumerate(version_ids)]
res = host.delegate(reqs, timeout=900)        # blocks; run long batches in a background cell
for r in res:
    print(r.get("name"), r.get("status"), r.get("error") or r.get("structured_output"),
          r.get("deviations"))
```

## Rules

- **Pin `model=` on every request.** If it is omitted, the child inherits
  the session's subagent model, then the tier policy, then the parent's
  model (Opus). Take ids from `host.list_models()`; never type one from
  memory. An unknown id fails that child on its first call.
- **Give the child what it needs.** A child sees only `task` and
  `context_summary`, never the parent conversation. Pass data as artifact
  version-id markers in the task (double-brace `artifact:VERSION_ID`),
  which resolve to readable paths on the child side.
- **Keep returns small.** Ask for an `output_schema` result or a saved
  artifact id, not more than ~10 KB of prose. Set `timeout=`.
- **Read `deviations`** before using a child's numbers. `["none"]` means
  full coverage; an entry starting `UNDECLARED` means coverage is unknown.
- **Children can park.** A child that asks a question or requests access
  waits until BEM answers its card in the session UI. A blocking call
  waits with it.
- **Control.** `host.children()` lists live children and
  `host.stop_child([...])` stops them. A user message mid-call
  backgrounds a blocking call; Stop or a cell interrupt cancels its
  children. `wait=False` and post-`timeout` children are collected later
  with `host.collect()`.
- **Cost check.** Child frames appear in `frames` with `parent_frame_id`
  set. Sum their `total_cost` and `token_class_usage` credits with the
  parent's when judging whether the offload paid.
