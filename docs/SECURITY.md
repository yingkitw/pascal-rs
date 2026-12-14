# Security Policy

## Supported versions

| Version | Supported |
|---------|-----------|
| 0.1.x   | Yes       |

## Reporting vulnerabilities

Please report security issues privately via GitHub Security Advisories on the repository, not in public issues.

Include:
- Description and impact
- Steps to reproduce
- Affected versions

## Dependency scanning

CI runs `cargo audit` (via `rustsec/audit-check`) on every push and PR — see the `audit` job in `.github/workflows/ci.yml`. Dependabot opens weekly PRs for Cargo dependency updates (`.github/dependabot.yml`).

To audit locally before merging dependency changes:

```bash
cargo install cargo-audit
cargo audit
```
