\name{sl_inspect_report}
\alias{sl_inspect_report}
\alias{sl_export_report}
\title{Inspect and export a source-bound scientific report}
\description{Lossless typed inspection and bounded local report export, reconstructed from existing scientific evidence rather than caller supplied projections.}
\usage{
sl_inspect_report(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, path = NULL,
    metadata = NULL, seal_store = NULL, snapshot_anchor = NULL,
    checkpoint_anchor = NULL, resources = NULL, evaluation_profile = NULL,
    extension = FALSE)
sl_export_report(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, export_path, action,
    path = NULL, metadata = NULL, seal_store = NULL,
    snapshot_anchor = NULL, anchor = NULL, checkpoint_anchor = NULL,
    resources = NULL, evaluation_profile = NULL, extension = FALSE)
}
\arguments{
\item{evaluation_profile}{Optional \code{"certified_scalar_r1"} for common probability. Select the same profile for planning, binding, execution and report custody. NULL keeps the default exact-reference contracts.}
\item{resources}{Optional exact named common-probability operational limits. Use the same contract to validate, dispatch, inspect and restore. NULL selects the historical bounded route.}
\item{source,execute_source,report_source}{Raw native source bytes.}
\item{namespace,revision,capability,store,snapshot_label}{Exact registered source identity, capability and logical request labels.}
\item{path}{Existing trusted source-bound live execution directory, or NULL for historical custody.}
\item{metadata}{Exact source-bound nominal metadata when required by the live profile.}
\item{seal_store,snapshot_anchor}{Existing trusted W4 snapshot directory and independently retained snapshot anchor for historical custody; otherwise NULL.}
\item{export_path}{Explicit bounded local export file outside the evidence directory.}
\item{action}{Publish a new file or verify an existing file.}
\item{anchor}{Independently retained producer export anchor, required for verification only.}
\item{checkpoint_anchor}{Independent retained_origin checkpoint anchor when inspecting or exporting a live boundary; otherwise NULL.}
\item{extension}{Select common probability extension custody with TRUE and provide the composed \code{seal_store} and \code{snapshot_anchor}. Optionally supply the live append \code{path}; its exact bytes must match the anchored append boundary. The default retains ordinary report custody.}
}
\value{Inspection returns lossless typed native cell records and report accounting. Publication returns byte, report and snapshot identities; verification reconstructs and checks the expected projection.}
\details{Present NULL fields remain distinct from fields not defined by the native cell. The complete record retains native status, reason, population, denominator and uncertainty contracts; no numeric coercion or substituted denominator is applied. Historical report inspection uses the independently anchored W4 snapshot; ordinary sl_report remains a current view. Export verification never deserializes the export and requires independently retained scientific custody and anchor. An export alone is not a replay ledger, signature, portable interchange, or authority for general scientific admission. Existing same-build and trusted-local limitations apply. No scientific realization, automatic deletion, concurrency or power-loss durability is claimed.}

