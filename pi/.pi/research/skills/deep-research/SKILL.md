---
name: deep-research
description: Run source-verified pre-project research across web docs, papers, GitHub, HuggingFace, and hard limitations, producing durable Feynman-style Markdown docs with provenance.
---

# Deep Research

`$SKILLBASE` is the directory containing this `SKILL.md`.

## Contract

1. **URL or it didn't happen.** Never fabricate a paper, repo, model, dataset, metric, or benchmark.
2. **Read before summarizing.** Treat Perplexity snippets as leads; verify primary sources before citing architecture, limits, pricing, or licenses.
3. **Preserve uncertainty.** Label `primary`, `secondary`, and `inference`. Record contradictions and missing evidence.
4. **Docs-only.** Never edit application source code. Never use browser automation unless requested.
5. **Durable output.** Write `outputs/<slug>.md` and `outputs/<slug>.provenance.md`. If a tool fails, continue degraded and mark `Verification: BLOCKED` or `PASS WITH NOTES`.

## References

Load only the references needed for your axes:

| Axis / Step | File |
| --- | --- |
| Web, official docs, `llms.txt` / `.md` | `$SKILLBASE/references/px-web.md` |
| GitHub repos, issues, releases, licenses | `$SKILLBASE/references/github.md` |
| HuggingFace models, datasets, Hub cards | `$SKILLBASE/references/huggingface.md` |
| Academic papers (`scholar` + arXiv) | `$SKILLBASE/references/papers.md` |
| Real-world limitations, pricing, failure modes | `$SKILLBASE/references/limitations.md` |
| Output & provenance templates | `$SKILLBASE/references/output.md` |
| Post-write prose review (Orwell + Feynman) | `$SKILLBASE/references/prose.md` |

## Workflow

Derive `<slug>`: lowercase, hyphenated, ≤5 words.

1. **Plan & Scale:** Write `outputs/.plans/<slug>.md` with key questions, selected axes, and scale:
   - **Direct** (narrow / ≤10 tool calls): search and verify yourself; save notes to `outputs/.drafts/<slug>-research.md`.
   - **Parallel** (broad / multi-domain): fan out 2–4 `web-search-researcher` workers via `pi-subagents` (`outputs/.plans/<slug>-workflow.js` → `runs.all([...])`), one per axis, naming which `$SKILLBASE/references/*.md` file each worker should read.
2. **Gather & Verify:** Follow the loaded `$SKILLBASE/references/*.md` playbooks.
3. **Synthesize:** Read `$SKILLBASE/references/output.md` and write `outputs/.drafts/<slug>-draft.md` yourself (never delegate synthesis) with inline `[N]` citations.
4. **Review & Audit:** Read `$SKILLBASE/references/prose.md` and tighten the draft. Verify URLs/claims yourself in Direct mode, or run built-in `evidence-auditor` in Parallel mode and fix fatal issues.
5. **Deliver:** Write `outputs/<slug>.md` and `outputs/<slug>.provenance.md`, verify both exist on disk, and reply briefly with links.
