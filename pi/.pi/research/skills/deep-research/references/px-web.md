# Web, Docs & `llms.txt` Search (`px` + `curl`)

## Discovery (`px` / Perplexity)
- Use `perplexity_search` with `sources: ["web"]` and `mode: "pro"` (use `mode: "reasoning"` for architectural comparisons or tradeoffs).
- Run 2–4 distinct query angles before fetching pages:
  - official documentation & release notes
  - architecture / implementation guides
  - "X vs Y" comparisons and benchmarks
- Use `perplexity_deep_research` only for broad initial landscape sweeps (multi-step, takes minutes).
- Use the `px` codemode tool with `Promise.allSettled([...])` when running multiple structured queries in parallel.

## Primary Verification (`llms.txt`, `.md`, `.txt`)
- Whenever you know a product or library domain (e.g. `https://vite.dev`), always probe for `llms.txt` first:
  ```bash
  curl -sL https://<domain>/llms.txt | head -n 120
  ```
- **Always fetch `.md`, `.txt`, and `llms.txt` URLs with `curl -sL`**, and follow relevant linked `.md` sub-pages the same way.
- Never use browser automation (`control-chrome`, `control-browser`, etc.) unless explicitly requested.

## Quality Filter
- Prefer official docs, changelogs, specs, and primary benchmarks.
- Reject undated SEO listicles and unattributed AI summaries.
