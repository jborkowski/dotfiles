# Limitations & Real-World Failure Modes (`px` Social + Web)

## Discovery (`px` / Perplexity)
- Run `perplexity_search` with `sources: ["social", "web"]` (`mode: "pro"` or `"reasoning"`) targeting real-world production friction:
  - `<tool/method> limitations OR gotchas OR postmortem OR "switched away"`
  - `<tool/service> pricing trap OR rate limits OR hidden costs`
  - `<X> vs <Y> production benchmark OR migration issues`

## Primary Verification
- Treat forum/Reddit/HN claims as `low`-confidence leads until traced back to a primary source (a GitHub issue via `gh`, an official limits/pricing page, or a reproducible benchmark).
- Record unverified community reports explicitly as `secondary / low confidence` rather than dropping them or overstating them.
