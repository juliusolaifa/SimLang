# M1 public serial CLI

C1 qualifies ordinary **fresh** execution under the same bounded native
scientific profile as explicit fresh execution. Use:

    SIMLANG_RUN_ROOT=/exact/absolute/new-root SIMLANG_RUN_OCCURRENCE=registered-label simlang run study.sl

Alternatively, give both \`--root\` and \`--occurrence\`, optionally with
\`--fresh\` and \`--study\`. An explicit selection has priority as a pair. Partial
command-line selection is a configuration error. Explicit \`--fresh\` requires
the two options and ignores the environment defaults. The source controls the
relative store, execution request, roster, streams and report definition.
Ordinary fresh runs bind the canonical absolute source locator. The explicit
fresh interface preserves the supplied locator.

The root is created exclusively. An existing root is a storage conflict and
keeps the legacy \`CLI_ROOT_IO\` diagnostic. With neither a configuration pair
nor an explicit pair, the CLI reports \`NATIVE_EXECUTION_UNAVAILABLE\` with the
required configuration. Static source and capability refusals preserve the
native diagnostic. A successful exit emits the byte-identical native report
with a trailing newline after verifying the complete producer and evaluation
rosters and their unit closures. Discovery and inspection confer no authority.

C2 public recovery and complete M1 scientific closure are separately gated.
C1's two four-unit fixtures reuse the registered SampleMeanDemo recipe. The
independent numerical tolerance for the small scalar reductions is 2e-15
absolute and relative. Original RNG numerators and successor states are exact.
