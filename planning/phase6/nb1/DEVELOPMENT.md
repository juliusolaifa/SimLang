# NB1 development record

The implementation and qualification harness were prepared separately from M1
against the adopted NB0 repository tree. The native executable used during
development was copied from the retained, qualified M1 artifact and verified
against the original archive and executable fingerprints in `profile.json`.

Development checks exercised native check/plan transport, Unicode selection,
header refusal, source association, output limits, cancellation and child
cleanup. The Python package was built and installed. These checks establish
development readiness; they do not establish actual Jupyter wire compatibility.

The local workspace refused listening sockets needed by Jupyter: TCP discovery
and IPC binding reported `Operation not permitted`. That environment limitation
was retained as a failed local startup observation. Socket restrictions were
not bypassed. The dedicated GitHub Linux workflow is the acceptance environment
for the installed kernel, actual Jupyter clients and saved-notebook roundtrip.

Independent source review led to corrections before the first candidate:

- Retain native ownership of Unicode study-selector normalization.
- Cancel a dedicated operation task without canceling the kernel dispatcher;
  make repeated interruption and child reaping bounded.
- Keep native children in the kernel's managed process group.
- Drain and reap children after bounded-output refusal.
- Clean up a kernel when test-client startup fails.
- Use the asynchronous kernel manager with `nbclient`, with explicit assertions
  for each example cell and its one deliberate refusal.

The retained GitHub run, exact candidate commit and artifact contents determine
qualification status. No native rebuild, scientific campaign or M1 acceptance
test is part of NB1.

## NB1-R1 source-custody correction

The first published candidate `3f953a1591631dc708513ddcd0259cc5e5ccec31`
completed GitHub run `53223222352`, attempt `1`, job `164818623928` with
31 passing cases and 716 assertions. Artifact `18434886488` is preserved with
ZIP SHA-256 `1e45496f82786f589711bb7c6da4743e86a3702854f79f07bee2ca4951cf3a4c`.
Independent inspection verified its logs, all 157 evidence payload hashes,
the installed package, the 17 CLI/notebook response comparisons and preservation
of all 1,789 baseline entries. This passing run is retained as historical
evidence; it does not close the subsequent source-review finding.

Independent source review found that a saved native refusal retained its hash
and diagnostic span but not the exact old source text after the visible cell
was edited. Early adapter refusals had no submitted-source association. NB1-R1
retains a bounded exact submitted-cell snapshot before configuration, directive
and duplicate validation, carries that association through unsuccessful
outcomes, and explicitly limits oversized or invalid-encoding requests. Focused
installed-client checks cover error snapshots, duplicate/conflicting payloads,
interruption and saved historical diagnostics after editing.

The installation instructions also restore the native executable bit after
artifact extraction. This changes no binary bytes or native authority. NB1-R1
requires a new exact-commit run of the same isolated interface qualification;
the original M1 scientific tests and native build remain outside its scope.
