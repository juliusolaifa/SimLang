# SimLang notebook inspection

NB1 provides a Jupyter kernel for checking complete SimLang source modules and
inspecting their scientific plans. Selecting **SimLang (inspection only)** and
running a cell requests inspection. It does not execute the declared study,
draw samples, open a scientific store or materialize a scientific report.

The adapter uses the existing native engine. The qualified profile pins Python
3.12, the locked Jupyter dependencies, Ubuntu 24.04 x86_64, and native
`0.1.0-dev.7` at build `1fc9b271dda68d345b926eb0ff9ee3f767bbe6c1`.
The exact supported binary SHA-256 is
`e98fa1324ce9c4ca5ab108c1aab73a478295ddc73e6db5f993e47549493a6d1c`.
Its original qualification artifact is
[18434275320](https://github.com/juliusolaifa/SimLang/actions/runs/53219947201/artifacts/18434275320).
An engine upgrade requires a separately checked interface profile.

## Install the package and kernel

Use a Python 3.12 environment and the wheel, dependency lock, example notebook
and pinned native binary retained with the NB1 qualification artifact. The
following commands use example local paths; select your actual paths:

```sh
python3.12 -m venv .venv
.venv/bin/python -m pip install --require-hashes --only-binary=:all: -r requirements-linux-py312.lock
.venv/bin/python -m pip install --no-deps simlang_notebook-0.1.0a1-py3-none-any.whl
chmod +x /absolute/path/to/simlang
.venv/bin/python -m simlang_kernel.install --user \
  --engine /absolute/path/to/simlang \
  --engine-sha256 e98fa1324ce9c4ca5ab108c1aab73a478295ddc73e6db5f993e47549493a6d1c
```

The installer also accepts `--prefix /absolute/path/to/prefix` for an isolated
installation. The kernelspec uses the installing Python interpreter; keep that
environment and the native binary available. A client outside that prefix must
be configured to discover its `share/jupyter` directory. The engine path must
be absolute. Restore the executable bit after extracting the artifact; downloaded
artifact files may not retain their original permissions. The supplied digest
must come from trusted qualification evidence,
not from an unknown binary's own claims. The installer verifies the digest and
the native version/build/inspection profile; the adapter rechecks them for use.

This package supplies a kernel, not a notebook server or graphical application.
The qualified integration uses the pinned `jupyter_client` and `nbclient`
messaging paths. A particular JupyterLab, VS Code or Quarto version is not
qualified by those tests alone.

## Write a complete program in each cell

A plain code cell is sent to the native `check` operation. It must contain one
complete combined source module. A module with one study can use the engine's
unique-study selection. With multiple studies, choose one explicitly.

The optional first line selects the inspection operation and study:

```text
%%simlang plan --study SampleMeanDemo
```

Place the complete SimLang module below that line. `check` and `plan` are the
only allowed directive operations. The directive is notebook transport syntax,
not a SimLang declaration. The adapter retains both the exact submitted cell
digest and the exact UTF-8 module-body digest; it removes only the documented
directive line before invoking the engine. It never rebuilds a program from
earlier cells, evaluates Python or changes mathematical literal spellings.

The [example notebook](examples/inspection.ipynb) contains complete native
examples, an intentional invalid reference, and an edited replication count.
The error is deliberate and demonstrates a typed inspection refusal. Every
valid cell is independently checkable. Existing `execute` and `report`
declarations are inspected as prospective source requests; they are not run.

## Read the result

Successful cells display an **inspection-only** label and an inspectable JSON
record. It retains the operation, submitted source association, selected study,
engine version/build and binary fingerprint, and the engine's original typed
document. The native source locator is temporary provenance; scientific and
source content identities retain the native schema.

Native refusals appear as Jupyter errors with the original structured native
diagnostic retained. The adapter also reports bounded transport/configuration
errors distinctly. Diagnostic byte spans refer to the exact module body;
reported cell positions account for the optional directive and Unicode
representation. Scientific execution, dispatch and admission flags remain
false for this interface.

For every bounded valid UTF-8 submission, the result also retains the exact
submitted cell text and its fingerprint, including unsuccessful outcomes. The
header-to-body mapping identifies the module inspected by the engine. Editing
the visible cell therefore does not erase the source behind an old diagnostic.
Requests outside the source or encoding bounds receive an explicitly limited
source association instead of embedding an oversized or invalid snapshot.

Outputs describe the source snapshot submitted for that request. If the client
supplies a cell identifier, observed newer submissions can mark a prior
association as superseded. Optional metadata is not required for checking and
does not authorize scientific effects. The kernel cannot see an unsent edit.
Reopening a notebook's saved output displays historical presentation, not
reconstructed engine authority.

## Bounds, repeats and interruption

The default profile limits source bodies to 1 MiB and limits each native
operation to ten seconds. Output and request-history limits are bounded by the
adapter. Supported environment overrides may reduce limits but cannot increase
the qualified ceilings. Reaching the bounded duplicate-request ledger requires
a fresh kernel session rather than silently evicting request identities.

A repeated logical client-session/message identifier is refused before another
native inspection; a conflicting payload has a separate refusal. Jupyter's
own authenticated-wire replay handling remains a separate transport layer.
A request enters that ledger after source-envelope, configuration and request-ID
validation. Rejected malformed, oversized or invalid-encoding source envelopes
are unadmitted requests; their limited association grants no native invocation.
A deliberate new cell request performs a fresh inspection with a new request
association and still performs no scientific work.

Message-mode interruption cancels the current inspection child and returns a
bounded operational disposition. Kernel-manager shutdown/restart ends the
session. Interruption is not a scientific failure, mathematical nonexistence
or a zero result. Native execution, persistence, recovery and automatic retry
are outside NB1. No development qualification driver is exposed through the
kernel. Completion, object inspection, interactive stdin, user expressions,
debugging and arbitrary host magics are not implemented scientific surfaces.

## Development and qualification

The workflow retrieves the pinned native archive from its original artifact.
The repository qualification entrypoint, `tools/run_nb1_qualification.py`,
verifies that archive and preservation of the adopted repository tree,
builds and installs the Python wheel into the test environment, installs an
isolated kernelspec and runs `qualification/nb1/run.py` through actual Jupyter
clients. The artifact retains the wheel/source distribution, example notebook,
exact source/dependency inventories, protocol evidence and typed outcomes.

This is an interface qualification. Native scientific tests, production
campaigns, package mathematics and M1 acceptance are not rerun or extended.
