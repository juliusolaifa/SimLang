# SimLang — private R reference interpreter 0.0.0.9159

Native SimLang is the scientific language. R is the reference host for explicit source ingestion, execution and custody; it is not an alternate scientific declaration DSL. These examples are deliberately reduced, not full campaigns. R 4.5.2 is the tested development environment. No general release is authorized.

## Native scientific study

The installed examples under `examples/public` contain native study, execute and report declarations. For example, the fixed composition study uses:

```simlang
operation Statistics {
    output center : ℝ = mean(X)
    output spread : ℝ₀₊ = sd(X)
}
method Student {
    m = Statistics.center
    s = Statistics.spread
    c = quantile(StudentT(n - 1), 0.975)
    output C : ConfidenceSet(center) = interval(m - c × s / sqrt(n), m + c × s / sqrt(n))
}
evaluate {
    R = coverage(Student.C)
}
```

The complete installed study includes design, generation, target and replication declarations. Its native requests are:

```simlang
execute ComposedMean {
    store = "results/11-composition"
}
report ComposedMean {
    store = "results/11-composition"
    snapshot = "snapshot-001"
    table(R)
}
```

Run the installed public-only example from the R host:

```r
library(SimLang)
source(system.file("examples", "public", "run-public.R", package="SimLang"))
run_public_examples()
```

The script performs validation, request binding, selected execution, restore, audit, reporting, typed inspection, anchored export verification, W4 snapshot custody, and compatible extension. Temporary evidence is cleaned up by the example. In actual use, retain evidence and independent producer anchors separately.

## Public host interfaces

| Operation | Purpose |
|---|---|
| sl_read | Read exact native source bytes |
| sl_parse_source | Parse native syntax; not scientific readiness |
| sl_compile | Static elaboration; inherited default and explicit selected-study scope |
| sl_capabilities | Inventory scoped reference capabilities and refusals |
| sl_validate | Explicit prospective or static validation |
| sl_bind_requests | Bind native execute/report source and logical labels |
| sl_execute | Explicit start, selected run, restore, recover and audit |
| sl_report | Current unsealed native report |
| sl_extend | Bounded serial source-pair origin publication, fresh evaluation or retained extension |
| sl_snapshot | W4 trusted-local immutable seal, restore and selected audit |
| sl_inspect_report | Exact typed cells from live or independently anchored W4 evidence |
| sl_export_report | Publish and independently verify a bounded same-build projection |

The eleven public lifecycle profiles are listed in `sl_capabilities()`. Normal estimation and hypothesis testing require explicit source-bound nominal metadata. Sequential precision is restricted to ordered explicit batches through the first registered look. Extension is a distinct source-pair operation; the original parallel request is refused, never silently converted. The serial example deliberately uses a separate native request with `backend = serial` and no workers.

Current reports are not historical snapshots. Exports are projections, not scientific ledgers, and verification reconstructs evidence independently. Missing values and unavailable uncertainty are not zero. No general admission, full campaign, parallel dispatch, untrusted import, cross-build portability or production release is implied.

## Inherited interfaces

The original `sl_6d_*` and `sl_6e_*` interfaces remain supported in their bounded Normal sample-mean scope. They take a native character source rather than raw bytes. Supply the registered procedure explicitly as `fixed_iid_normal_mean_delta_v1`. See the existing help pages for exact signatures.

The living SimLang Standard Library Reference documents native mathematical operations and forms separately from these host APIs. The [0.0.0.9203 candidate reference](inst/library-reference/SimLang-Standard-Library-Reference.md) records the RC2 library profile and installed native examples. This candidate does not deploy or modify the live private library.
