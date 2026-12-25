# Academic Paper Search (`px` Scholar + arXiv)

## Discovery (`px` / Perplexity)
- Run `perplexity_search` with `sources: ["scholar"]` (and `["scholar", "web"]` when connecting papers to official codebases).
- Query 2–3 phrasings (method name, problem name, survey/benchmark + year) so seminal work isn't missed by a single phrasing.

## Primary Verification (`curl -sL`)
Verify paper metadata, benchmarks, and author-stated limitations directly from arXiv before citing numbers:

```bash
# Abstract, authors, date, comments
curl -sL "https://arxiv.org/abs/<arxiv-id>"

# Full HTML text (when conclusions depend on ablations, datasets, or limitations)
curl -sL "https://arxiv.org/html/<arxiv-id>"
```

## What to Record
- Exact title, year, arXiv ID / DOI, direct URL, datasets/benchmarks evaluated, and author-stated limitations.
- Never infer paper details from title or snippet alone when a direct read is possible.
