# GitHub Search (`px` + `gh` CLI)

## Discovery (`px` / Perplexity)
- Run `perplexity_search` (`sources: ["web"]`, `mode: "pro"`) with `site:github.com` to discover candidate repositories, issues, discussions, and benchmark repos:
  - `site:github.com <topic> benchmark OR implementation`
  - `site:github.com <owner/repo> issues limitation OR memory OR slow OR breaking`

## Primary Verification (`gh` CLI)
Always verify candidate repositories directly with `gh` before citing activity, health, or limits:

```bash
# Activity, stars, license, archived status
gh repo view <owner/repo> --json description,stargazerCount,pushedAt,licenseInfo,isArchived,url

# Real-world limitations, bugs, scaling/memory traps
gh issue list -R <owner/repo> --search "limitation OR bug OR slow OR memory OR breaking" --limit 15

# Recent releases and breaking changes
gh release list -R <owner/repo> --limit 5

# README (raw markdown)
gh api repos/<owner>/<repo>/readme --jq '.content' | base64 -d | head -n 200
```

## What to Record
- Exact repo URL, license, last `pushedAt` date, and archived status.
- Concrete open issues or release caveats that represent hard project limitations.
