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
