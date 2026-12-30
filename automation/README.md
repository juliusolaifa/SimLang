# AD1 — autonomous development contract and milestone registry

This is a non-executing candidate on an isolated branch from 5bfbec7b4718ca5757057a150b455f0baec5376a, frozen C3, SimLang 0.0.0.9128. It adds no interpreter code and does not alter the existing native qualification workflow. The historical C1–C7 register remains authoritative; coarse stage dependencies here are conservative sequencing constraints for automation, not replacements for DR01–DR10 or proof of scientific closure.

## Files

AGENTS.md: permanent candidate instructions. roadmap.json: exact pinned authority and stage registry. state.json: disabled initial observation, not a live coordination database. policies/limits.json: all execution budgets zero. verify_contract.py and tests: offline static checks. CI validates these contracts only; no Codex, secrets, repository mutation or native scientific testing.

## Future gates

AD2: deterministic state transitions, atomic durable compare-and-swap, single-writer lease, stale/duplicate event refusal keyed by repository/workflow/run/attempt/commit, crash recovery and read-only monitor. AD3: separately approved agent credential, trusted pinned runner, bounded workspace-only implementation, no policy changes and explicit dispatch. AD4: independent trusted qualification and artifact verification, actual log evidence, mutation and failure controls, no self-certification. AD5: one approved real milestone end-to-end. AD6: multiple milestones within an explicit approved window. AD7: reference sync preparation and qualification, with deployment approval retained. No later gate is implemented here.

C4 is the next scientific stage per the C3 freeze. It has no approved automation execution contract in this registry. A future per-milestone contract must pin authority/requirement IDs, parent, exact scope and editable paths, dependencies, immutable required tests/markers/artifacts, resource limits, correction limits, expected dispositions, stop conditions and explicit operator approval. Fail closed on ambiguity, stale base, branch drift, quota exhaustion, missing evidence, conflicting writers, changed mathematics or unapproved scope. No duplicate agent invocation; no scheduled loop yet.

Run `python3 automation/verify_contract.py` and `python3 -m unittest discover -s automation/tests -v`. Static PASS does not qualify the agent, concurrency, persistence, cost controls, GitHub dispatch or scientific development.
