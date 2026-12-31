\name{sl_extend}
\alias{sl_extend}
\alias{sl_snapshot}
\title{Explicit compatible extension and retained snapshot custody}
\description{Bounded same-build scientific extension and trusted-local snapshot operations. Existing scientific and custody engines remain authoritative.}
\usage{
sl_extend(old_source, new_source, execute_source, report_source,
    namespace, old_revision, new_revision, old_store, store,
    snapshot_label, action, origin_slots = integer(),
    destination_slots = integer(), checkpoint = NULL,
    expected_sha256 = NULL, origin_execute_source = NULL,
    origin_report_source = NULL, origin_snapshot_label = NULL,
    origin_path = NULL, origin_checkpoint_anchor = NULL,
    capability = NULL, path = NULL,
    origin_resources = NULL, resources = NULL, extension_seal_store = NULL)
sl_snapshot(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, seal_store,
    action, path = NULL, anchor = NULL, slots = NULL, resources = NULL,
    evaluation_profile = NULL)
}
\arguments{
\item{evaluation_profile}{Optional \code{"certified_scalar_r1"} for common probability. Select the same profile for planning, binding, execution and report custody. NULL keeps the default exact-reference contracts.}
\item{resources}{Optional exact named common-probability operational limits. Use the same contract to validate, dispatch, inspect and restore. NULL selects the historical bounded route.}
\item{origin_resources}{Original resource limits for the independently anchored common-probability origin.}
\item{old_source,new_source,source,execute_source,report_source}{Raw native source bytes. The legacy extension requires a distinct source pair and an explicit serial destination request. Common probability requires embedded execute and report requests and NULL for their separate arguments.}
\item{namespace,old_revision,new_revision,revision}{Exact scientific identity strings.}
\item{old_store,store,snapshot_label}{Exact native logical labels, not host paths.}
\item{action}{Legacy extension: publish_origin, evaluate_fresh, extend_retained or extend_origin. Common probability extension: extend_retained or extend_and_seal. Snapshot: seal and restore; audit for W4 profiles, continue for common profiles, or restore_extension for common probability.}
\item{origin_slots,destination_slots,slots}{Explicit bounded zero-based integer selections; at most 24 per selection.}
\item{checkpoint,expected_sha256}{Explicit trusted local origin file and independently retained producer byte digest for retained extension. Publication requires a new file.}
\item{origin_execute_source,origin_report_source,origin_snapshot_label}{Standalone requests for legacy extend_origin. The common extension requires the origin report label and uses the embedded source requests.}
\item{origin_path,origin_checkpoint_anchor}{Legacy origin ledger directory and periodic boundary anchor, or a common origin seal directory and independently retained snapshot anchor.}
\item{capability}{Nested bootstrap, sequential precision or a common scientific capability for snapshots. Use common_probability explicitly for the common extension. NULL retains the legacy extension.}
\item{seal_store}{Explicit existing trusted directory separate from the live execution directory.}
\item{extension_seal_store}{Existing trusted directory for a new composed seal with \code{action = "extend_and_seal"}. Keep it separate from the predecessor seal directory and the append ledger.}
\item{path}{Live ledger for seal, fresh ledger directory for continue, or appended-only ledger directory for the common extension.}
\item{anchor}{Independently retained producer anchor for restore, continue or audit.}
}
\value{An extension receipt with scoped evaluation or a producer anchor, or a snapshot anchor, restored report or selected W4 replay result.}
\details{Ordinary resume remains sl_execute restore and explicit run. Extension is a different source-pair operation with no silent serial downgrade of parallel requests. Legacy origin publication is manually selected and bounded. The extend_origin action consumes a current, independently anchored periodic boundary produced by the registered retained_origin lifecycle. It checks the original source and native requests, exact reserved allocation and method compatibility. It does not replay origin science; missing retained records block. Historical-prefix selection from an advanced ledger is not qualified. Snapshot restoration does not need the live ledger and does not recompute science. The native report label is bound to its execution store; current sl_report views remain unsealed. Same-build trusted-local R serialization only; no hostile import, cross-build portability, concurrency, general scientific admission or deletion.}
\section{Common lifecycle}{An anchored snapshot can restore a report or populate a fresh continuation ledger with exact original events. Subsequently run explicit pending slots with \code{sl_execute}. The one-scenario composed common probability extension preserves the scientific revision, producer definitions and allocation prefix. It can add evaluations or append replicates. Its report projection uses still-valid origin receipts and any explicitly run appended units; original receipts are never rewritten as destination execution events.}
\section{Successive extension}{Use \code{extend_and_seal} with an explicit common probability reservation and the full set of pending appended slots. The predecessor must have recorded every declared unit. Its seal can be ordinary or composed. The output anchor identifies a new seal containing predecessor bytes and destination append evidence. \code{restore_extension} reconstructs the combined report from the independently retained anchor. Supply that seal and anchor as the predecessor of the next strictly larger same-build cohort. Reuse preserves each issuing plan, receipt version and assigned stream.}

