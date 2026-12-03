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

There is no CI pipeline configured yet (`.github/workflows/` does not exist). Run the audit locally before merging dependency changes:

```bash
cargo install cargo-audit
cargo audit
```
