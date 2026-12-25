# HuggingFace Search (`px` + Hub API & Cards)

## Discovery (`px` / Perplexity)
- Run `perplexity_search` with `site:huggingface.co` (`sources: ["web", "scholar"]`, `mode: "pro"`) to locate candidate models, datasets, leaderboards, and community discussions:
  - `site:huggingface.co <topic> model OR dataset`
  - `site:huggingface.co <org/model> benchmark OR limitation OR license`

## Primary Verification (`curl -sL`)
Never claim a model or dataset is usable until you inspect its Hub metadata and card directly:

```bash
# Model metadata (downloads, tags, gated status, license, pipeline_tag)
curl -sL "https://huggingface.co/api/models/<org>/<model>"

# Dataset metadata
curl -sL "https://huggingface.co/api/datasets/<org>/<dataset>"

# Model card or dataset card (full markdown)
curl -sL "https://huggingface.co/<org>/<model>/raw/main/README.md"
curl -sL "https://huggingface.co/datasets/<org>/<dataset>/raw/main/README.md"
```

## What to Record
- Exact Hub URL, license, gated/auth requirement, parameter count or dataset size/splits, and stated hardware/VRAM or evaluation limits.
