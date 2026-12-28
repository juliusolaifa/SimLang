# SimLang — private development repository

Canonical R reference interpreter source is `SimLang/`. This repository is a retrospective migration from immutable source ZIPs, not contemporaneous Git history. Books I–III remain separately versioned. No scientific code was altered during migration.

`qualification/verify_native.R` and its adjacent fixtures are the exact focused suite from the selected milestone. Older scripts and original archive manifests are retained for provenance; `qualification/archived_run_native.py` requires the original complete archive layout and is not the Git runner. Large nested historical ZIPs and native evidence archives remain external; see `history/archive-register.tsv`.

Run `python3 tools/run_qualification.py --verify-only` to check committed source. Run without the option for the focused installed-package native suite. The latter requires R >= 4.5.2 and digest; it builds from `git archive HEAD` and stores evidence outside this repository. No native rerun is required merely to migrate the unchanged source.

Main is the qualified baseline; use a short-lived feature branch for new work. Commit implementation, fixture changes and the updated package manifest together. After native PASS, record evidence and merge/tag. Keep the frozen source and original archive history; never force-push qualified tags. Future full distribution archives are reserved for significant freezes. Public distribution clearance remains pending; this is a private research-development repository, not production release.
