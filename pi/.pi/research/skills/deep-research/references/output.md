# Output Templates

## 1. Research Brief (`outputs/<slug>.md`)

```markdown
# Research: <Topic>

## TL;DR
2–4 sentences giving the direct verdict, best supported options, and biggest blocker/limitation.

## Mental Model
Plain-language, first-principles explanation of how the space or mechanism works.
Include a Mermaid diagram only when the structure is directly supported by verified sources.

## Findings

### <Axis 1: e.g., Papers & Technical Foundations>
Concise, cited findings using inline `[1]`, `[2]` references.
Label any synthesis step that goes beyond the source explicitly as **Inference:**.

### <Axis 2: e.g., GitHub Ecosystem & Implementations>
...

### <Axis 3: e.g., HuggingFace Models & Datasets>
...

## Limitations, Constraints & Risks
Group hard limits clearly so they cannot be missed:
- **Technical limits:** latency, memory/VRAM, context/scale ceilings, accuracy failure modes [N]
- **Licensing & access:** license terms, gated weights/datasets, API/rate limits, pricing traps [N]
- **Maturity & maintenance:** repo activity, open blocking issues, breaking-change risk [N]

## Contradictions & Disputed Claims
Record conflicting benchmarks, claims, or docs with sources for each side. Write "None found" if none surfaced.

## Gaps & Open Questions
What could not be verified, what data is missing, and what needs a hands-on spike/experiment.

## Evidence Table

| # | Source | URL | Key Claim | Type | Confidence |
|---|--------|-----|-----------|------|------------|
| 1 | Author / Org — Title (Year) | https://... | Specific verified claim | primary / secondary / self-reported | high / medium / low |

## Sources
1. Author / Org — Title (Year) — https://...
2. ...
```

Citation rules:
- Every `[N]` in the body must appear in `## Sources`, and every entry in `## Sources` must be cited at least once.
- Every quantitative claim, benchmark, or table row must trace to a verified URL or command output. Otherwise remove it or mark `TODO`.

---

## 2. Provenance Sidecar (`outputs/<slug>.provenance.md`)

```markdown
# Provenance: <Topic>

- **Date:** YYYY-MM-DD
- **Scale:** direct | parallel
- **Rounds:** <number>
- **Tools used:** perplexity_search (web/scholar/social), perplexity_deep_research, gh, curl
- **Sources consulted:** <count>
- **Sources accepted:** <count>
- **Sources rejected:** <count — dead, stale, SEO, or unverifiable>
- **Verification:** PASS | PASS WITH NOTES | BLOCKED
- **Verification notes:** <audit findings, dead links removed, or blocked checks>
- **Plan:** outputs/.plans/<slug>.md
- **Drafts:** outputs/.drafts/<slug>-*.md
- **Final brief:** outputs/<slug>.md
```
