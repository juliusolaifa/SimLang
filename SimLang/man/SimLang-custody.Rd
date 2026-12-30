\name{sl_extend}
\alias{sl_extend}
\alias{sl_snapshot}
\title{Explicit compatible extension and retained snapshot custody}
\description{Bounded same-build scientific extension and W4 trusted-local snapshot operations. Existing scientific and custody engines remain authoritative.}
\usage{
sl_extend(old_source, new_source, execute_source, report_source,
    namespace, old_revision, new_revision, old_store, store,
    snapshot_label, action, origin_slots = integer(),
    destination_slots = integer(), checkpoint = NULL,
    expected_sha256 = NULL, origin_execute_source = NULL,
    origin_report_source = NULL, origin_snapshot_label = NULL,
    origin_path = NULL, origin_checkpoint_anchor = NULL)
sl_snapshot(source, execute_source, report_source, namespace,
    revision, capability, store, snapshot_label, seal_store,
    action, path = NULL, anchor = NULL, slots = NULL)
}
\arguments{
\item{old_source,new_source,source,execute_source,report_source}{Raw native source bytes. Extension requires a distinct source pair and explicit serial destination request with store, backend and reuse_from, in that order.}
\item{namespace,old_revision,new_revision,revision}{Exact scientific identity strings.}
\item{old_store,store,snapshot_label}{Exact native logical labels, not host paths.}
\item{action}{Extension: publish_origin, evaluate_fresh, extend_retained or extend_origin. Snapshot: seal, restore or audit.}
\item{origin_slots,destination_slots,slots}{Explicit bounded zero-based integer selections; at most 24 per selection.}
\item{checkpoint,expected_sha256}{Explicit trusted local origin file and independently retained producer byte digest for retained extension. Publication requires a new file.}
\item{origin_execute_source,origin_report_source,origin_snapshot_label}{Exact standalone origin native requests and logical report label, for extend_origin only.}
\item{origin_path,origin_checkpoint_anchor}{Existing trusted origin ledger directory and independently retained current periodic boundary anchor, for extend_origin only.}
\item{capability}{Nested bootstrap or sequential precision.}
\item{seal_store}{Explicit existing trusted directory separate from the live execution directory.}
\item{path}{Exact live bound public execution directory for seal only.}
\item{anchor}{Independently retained producer anchor for restore or audit.}
}
\value{An extension receipt with native scoped evaluation or producer anchor; or a native W4 sealed snapshot anchor, restored record or selected replay result.}
\details{Ordinary resume remains sl_execute restore and explicit run. Extension is a different source-pair operation with no silent serial downgrade of parallel requests. Legacy origin publication is manually selected and bounded. The extend_origin action consumes a current, independently anchored periodic boundary produced by the registered retained_origin lifecycle. It checks the original source and native requests, exact reserved allocation and method compatibility. It does not replay origin science; missing retained records block. Historical-prefix selection from an advanced ledger is not qualified. Snapshot restoration does not need the live ledger and does not recompute science. The native report label is bound to its execution store; current sl_report views remain unsealed. Same-build trusted-local R serialization only; no hostile import, cross-build portability, concurrency, general scientific admission or deletion.}

