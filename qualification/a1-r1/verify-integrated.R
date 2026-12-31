source(file.path(commandArgs(TRUE)[[1L]],"qualification/a1-r1/helpers.R"))

# Fail before dispatch if this qualification ever requests unapproved work.
.a1r1_meter <- new.env(parent=emptyenv())
.a1r1_meter$draws <- 0L
.a1r1_meter$shared <- 0L
.a1r1_meter$methods <- 0L
suppressMessages(trace("sl_rc2_sample_local",where=ns,print=FALSE,tracer=quote({
    meter <- get(".a1r1_meter",.GlobalEnv)
    stopifnot(identical(D$type$law,"PointMass"),D$payload$rc2$steps==0L,meter$draws<32L)
    meter$draws <- meter$draws+1L
})))
for(n in c("sl_5b_step","sl_rc2_fit_from_state_local"))
    suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote(stop("unapproved random primitive or fit"))))
for(entry in c(shared="sl_rc1_shared_realize_local",methods="sl_m1_realize_method_local")) {
    type<-if(entry=="sl_rc1_shared_realize_local")"shared"else"methods"
    tracer<-substitute({
        meter<-get(".a1r1_meter",.GlobalEnv)
        stopifnot(meter[[kind]]<bound)
        meter[[kind]]<-meter[[kind]]+1L
    },list(kind=type,bound=if(type=="shared")32L else 64L))
    suppressMessages(trace(entry,where=ns,print=FALSE,tracer=tracer))
}
report_counts<-function(phase){
    q<-.a1r1_meter
    cat(sprintf("A1-R1 WORK %s: draw_calls=%d shared=%d methods=%d primitives=0 fits=0\n",
        phase,q$draws,q$shared,q$methods))
    flush.console()
}
seed_before <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
rng_before <- RNGkind()
run <- function(s,path,p,action,...)do.call(sl_execute,c(public(s),list(path=path,resources=p,action=action,...)))
report <- function(s,path,p)do.call(sl_report,c(public(s),list(path=path,resources=p)))
seal <- function(s,dir,p,action,...)do.call(sl_snapshot,c(public(s),
    list(seal_store=dir,resources=p,action=action,...)))

s <- fixture()
p <- policy(5,25)
path <- file.path(out,"multi-ledger")
start <- time_it("multi-unit start",run(s,path,p,"start"))
check(start$recorded==0L&&start$declared==25L)
refuse(run(s,path,p,"run",slots=0:24),"PUBLIC_EXECUTION_SLOTS")
refuse(run(s,path,p,"run",slots=c(0L,0L)),"PUBLIC_EXECUTION_SLOTS")
refuse(run(s,path,p,"run",slots=25L),"FULL_PLAN_SLOT")
refuse(run(s,path,p,"audit",slots=0L),"RC2_RESOURCE_AUDIT")
pending<-report(s,path,p)
check(all(vapply(pending$rows,function(x)x$cells$A$status=="Withheld"&&is.null(x$cells$A$denominator),logical(1))))
if(identical(tail(commandArgs(TRUE),1L),"empty-only")){
    passes("empty integrated preflight")
    quit(save="no")
}
a<-time_it("dispatch 24 deterministic units",run(s,path,p,"run",slots=23:0))
report_counts("first 24")
check(a$recorded==24L&&a$attempts==24L&&a$counts[["Pending"]]==1L)
mid<-report(s,path,p)
check(sum(vapply(mid$rows,function(x)x$cells$A$status=="Withheld",logical(1)))==1L)
b<-time_it("restore and dispatch final unit",run(s,path,p,"run",slots=24L))
report_counts("complete 25")
check(b$recorded==25L&&b$attempts==25L)
refuse(run(s,path,p,"run",slots=0L),"LEDGER_SELECTION")
v<-time_it("complete live report",report(s,path,p))
check(all(vapply(v$rows,function(x)x$cells$A$denominator==5L&&x$cells$A$value==0&&
    x$cells$Pair$denominator==5L&&x$cells$U$status=="Withheld",logical(1))))

# Reapply exact retained receipts in ascending order. This checks structural
# schedule invariance without executing the scientific tasks a second time.
l<-context(s,p)
fresh<-f("sl_c5_event_base")(l$header)
apply_retained<-function(state,slot,kind,detail){
    r<-list(sequence=state$sequence+1L,previous_sha256=state$tip,
        plan_id=l$context$plan$plan_id,kind=kind,slot=slot,attempt=1L,detail=detail)
    f("sl_c5_event_apply_local")(state,l$context$plan,list(record=r,sha256=f("sl_w1e4_hash")(r)),l$validator)
}
for(i in 0:24){
    fresh<-apply_retained(fresh,i,"begin",list(retry=FALSE))
    fresh<-apply_retained(fresh,i,"finish",b$state$terminal[[i+1L]])
}
reverse_report<-f("sl_m1_report_local")(l,fresh)
check(identical(reverse_report$rows,v$rows)&&!identical(reverse_report$snapshot_id,v$snapshot_id)&&
    identical(fresh$terminal,b$state$terminal))
dir.create(seal_dir<-file.path(out,"multi-seal"))
anchor<-time_it("seal with readback",seal(s,seal_dir,p,"seal",path=path))
check(identical(time_it("sealed restore",seal(s,seal_dir,p,"restore",anchor=anchor)),v))
continued<-file.path(out,"continued")
check(identical(time_it("stage and verify continuation",seal(s,seal_dir,p,"continue",anchor=anchor,path=continued)),v))
check(identical(report(s,continued,p),v))
bad<-p;bad$max_methods<-51
refuse(run(s,continued,bad,"restore"),"LEDGER_HEADER")
bad_anchor<-anchor;bad_anchor$sha256<-strrep("0",64)
refuse(seal(s,seal_dir,p,"restore",anchor=bad_anchor),"SEAL_DIGEST")
inspection<-do.call(sl_inspect_report,c(public(s),list(seal_store=seal_dir,snapshot_anchor=anchor,resources=p)))
check(inspection$accounting$recorded==25L&&inspection$accounting$attempts==25L)
export<-file.path(out,"multi-report.rds")
ea<-do.call(sl_export_report,c(public(s),list(export_path=export,action="publish",path=path,resources=p)))
verified<-do.call(sl_export_report,c(public(s),list(export_path=export,action="verify",path=path,resources=p,anchor=ea)))
check(isTRUE(verified$verified)&&identical(verified$anchor,ea))

origin<-fixture("1",5L)
destination<-fixture("1",7L)
reserve<-policy(1,7,streams=7,obs=14,methods=28,shared=14,attempts=2,reserve=7)
old<-file.path(out,"origin-ledger")
invisible(run(origin,old,reserve,"start"))
ol<-context(origin,reserve)
o<-run(origin,old,reserve,"restore")$state
invisible(f("sl_c5_event_append_local")(old,ol$context$plan,o,"begin",0L,1L,list(retry=FALSE),ol$validator))
check(run(origin,old,reserve,"recover",reason="before-science")$counts[["Interrupted"]]==1L)
refuse(run(origin,old,reserve,"run",slots=0L),"LEDGER_SELECTION")
check(run(origin,old,reserve,"run",slots=0L,retry=TRUE)$recorded==1L)
origin_full<-time_it("finish origin",run(origin,old,reserve,"run",slots=1:4))
report_counts("complete origin")
check(origin_full$recorded==5L&&origin_full$attempts==6L)
dir.create(old_seal<-file.path(out,"origin-seal"))
oa<-seal(origin,old_seal,reserve,"seal",path=old)
extension<-function(s,p=reserve,path=NULL,slots=integer(),anchor=oa)
    sl_extend(origin,s,NULL,NULL,namespace,revision,revision,store,store,label,"extend_retained",
        destination_slots=slots,origin_snapshot_label=label,origin_path=old_seal,
        origin_checkpoint_anchor=anchor,capability=cap,path=path,origin_resources=reserve,resources=p)
bad<-reserve;bad$reserve_units<-8;bad$max_streams<-8
refuse(extension(destination,p=bad),"RC4_EXTENSION_ALLOCATION")
refuse(extension(replace_source(destination,"T : ℝ = location","T : ℝ = 2")),"RC4_EXTENSION_COMPATIBILITY")
refuse(extension(destination,anchor=bad_anchor),"SEAL_DIGEST")
dest<-file.path(out,"appended-ledger")
ext<-time_it("anchored append two units",extension(destination,path=dest,slots=5:6))
report_counts("complete appendix")
check(ext$reused==5L&&ext$recorded==7L&&
    identical(ext$custody$origin_receipts,lapply(origin_full$state$terminal,function(x)x$sha256)))
check(f("sl_5a_extension")(ol$context$plan$identity$allocation,context(destination,reserve)$context$plan$identity$allocation))
check(identical(ext,extension(destination,path=dest))&&ext$report$rows[[1L]]$cells$A$denominator==7L)
check(identical(RNGkind(),rng_before))
seed_after<-if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
check(identical(seed_before,seed_after))
check(.a1r1_meter$draws==32L&&.a1r1_meter$shared==32L&&.a1r1_meter$methods==64L)
write_evidence(data.frame(stochastic_units=0L,deterministic_units=32L,draw_calls=.a1r1_meter$draws,
    returned_scalars=32L,primitives=0L,shared_means=.a1r1_meter$shared,
    method_calls=.a1r1_meter$methods,fits=0L,retry_before_science=1L,scientific_replays=0L),
    "deterministic-computation.tsv")
ledger_metrics<-function(label,path){
    files<-list.files(path,full.names=TRUE)
    bytes<-file.info(files)$size
    data.frame(label=label,count=length(files),total_bytes=sum(bytes),largest_file_bytes=max(bytes))
}
sizes<-rbind(ledger_metrics("25-unit live ledger",path),ledger_metrics("25-unit relocated ledger",continued),
    ledger_metrics("25-unit sealed payload",seal_dir),ledger_metrics("5-unit origin ledger",old),
    ledger_metrics("5-unit origin seal",old_seal),ledger_metrics("2-unit appended ledger",dest),
    data.frame(label="25-unit export projection",count=1L,total_bytes=file.info(export)$size,
        largest_file_bytes=file.info(export)$size),
    data.frame(label="25-unit serialized plan",count=1L,total_bytes=length(serialize(l$context$plan,NULL,version=3)),
        largest_file_bytes=NA_real_))
write_evidence(sizes,"checkpoint-storage.tsv")
saveRDS(list(forward=v,ascending=reverse_report,extension=ext),file.path(out,"deterministic-report-projections.rds"))
passes("integrated")
