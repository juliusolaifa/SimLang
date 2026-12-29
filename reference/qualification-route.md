# STL-R1 documentation qualification route

Preserved first increment: 1d52df144d883ddcec70198100a324d764f04c8e, branch feature/stdlib-reference-r1.

Native workflow run 52417270506 attempt 1 was cancelled after 15m37s. The logs show 97 verified source hashes, 76 R files, successful build/install, five reduced studies with 60 recorded units, then cancellation during inherited W1G3. No failed scientific assertion was observed and no overall PASS is claimed. Evidence: https://github.com/juliusolaifa/SimLang/actions/runs/52417270506/artifacts/18100788209

The dedicated docs/stdlib-reference-* branch family avoids the existing feature/** native trigger; the existing native workflow is unchanged. The new workflow fails closed if any path outside reference/ and its own workflow differs from the frozen W2H baseline. The reference and installed package identities are checked before rendering and before native execution.

The example qualification reuses the existing W2D3 runner unchanged, with its twelve reduced units, six coverage references, and incomplete/custody controls. It is not a full W2H requalification. The rendered HTML is retained as a private Actions artifact only; there is no deployment. Visual review remains separate from structural HTML checks. Future reference increments need their own reconciled qualified baseline and example coverage; this initial workflow is intentionally scoped to STL-R1.

Local commands (from a clean committed checkout): python3 reference/verify_scope.py; python3 reference/verify_reference.py; quarto render reference; python3 reference/verify_rendered.py.

Native run and rendering status must be taken from actual workflow logs, not inferred from this design record.
