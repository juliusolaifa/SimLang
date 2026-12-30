args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);repo<-dirname(root);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.10 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
tab<-function(p)read.delim(p,colClasses="character",check.names=FALSE,quote="",comment.char="")
d<-file.path(root,"c5-10");a<-file.path(repo,"planning","phase5-closure","c5-0")
r<-tab(file.path(d,"RECONCILIATION.tsv"));orig<-tab(file.path(a,"REQUIREMENTS.tsv"))
check(nrow(r)==13L&&!anyDuplicated(r$id)&&identical(r$id,orig$id)&&identical(r$obligation,orig$original_obligation))
check(all(r$group=="CG32")&&all(r$promotion=="NO_GENERAL_PROMOTION"))
check(sum(r$disposition=="SCOPED_SUPPORTED")==11L&&sum(r$disposition=="REGISTERED_CONDITIONAL_ONLY")==1L&&sum(r$disposition=="REGISTERED_RUNTIME_ONLY")==1L)
for(s in r$source)for(f in strsplit(s,";",fixed=TRUE)[[1L]])check(file.exists(file.path(repo,"SimLang","R",f)))
x<-tab(file.path(d,"CROSS_STAGE.tsv"));y<-tab(file.path(a,"CROSS_STAGE_REQUIREMENTS.tsv"))
check(nrow(x)==25L&&!anyDuplicated(x$id)&&identical(x$id,y$id)&&identical(x$owner_stage,y$closure_stage))
check(all(x$disposition %in% c("REGISTERED_CONDITIONAL_ONLY","PRIOR_DISPOSITION_RETAINED")))
g<-tab(file.path(d,"PROGRAM_GATES.tsv"));g0<-tab(file.path(a,"RELATED_PROGRAM_GATES.tsv"))
check(nrow(g)==35L&&identical(g$program,g0$program)&&identical(g$gate,g0$gate))
check(sum(g$disposition=="FULL_GATE_OPEN")==5L&&all(g$final_gate=="C7_RECONCILIATION_REQUIRED"))
pg<-tab(file.path(d,"ARCHITECTURE_GATES.tsv"));pg0<-tab(file.path(a,"ARCHITECTURE_GATES.tsv"))
check(nrow(pg)==88L&&identical(pg$gate,pg0$gate)&&identical(pg$requirement,pg0$requirement))
check(sum(startsWith(pg$gate,"PG"))==16L&&pg$disposition[pg$gate=="PG13"]=="GENERAL_GAP_OPEN")
check(all(pg$final_gate=="C7_RECONCILIATION_REQUIRED"))
e<-tab(file.path(d,"EVIDENCE.tsv"));check(nrow(e)==9L&&!anyDuplicated(e$run)&&all(e$attempt=="1"))
check(sum(as.integer(e$focused))==7838L&&all(as.integer(e$total)>=as.integer(e$focused)))
check(all(r$prior_run %in% e$run))
m<-tab(file.path(d,"MATRIX.tsv"));check(nrow(m)==7L&&!anyDuplicated(m$suite)&&all(file.exists(file.path(root,m$runner))))
# The reconciliation row is a separate administrative suite, not a
# replay of C5.1–C5.9. Require that row and an exact once-only inventory.
check(identical(m$replays[m$suite=="c5-reconciliation"],"reconciliation"))
replays<-unlist(strsplit(m$replays[m$suite!="c5-reconciliation"],";",fixed=TRUE),use.names=FALSE)
check(length(replays)==9L&&!anyDuplicated(replays)&&setequal(replays,paste0("c5-",1:9)))
# Exact Git blob SHA-1 for all frozen authority inputs, including original
# registers and architecture. Independent of installed source manifest.
auth<-tab(file.path(a,"AUTHORITY_BLOBS.tsv"));check(nrow(auth)==64L&&!anyDuplicated(auth$path))
for(i in seq_len(nrow(auth))){
 p<-file.path(repo,auth$path[i]);b<-readBin(p,"raw",n=file.info(p)$size)
 h<-c(charToRaw(paste0("blob ",length(b))),as.raw(0L),b)
 check(identical(digest::digest(h,algo="sha1",serialize=FALSE),auth$git_blob_sha[i]))
}
# Ownership/adapter binding checks; not a proof of a full dynamic call graph.
owners<-list("orchestration.R"=c("sl_c5_roster_extent","sl_c5_producer_records_local","sl_c5_event_run_local","sl_c5_extension_work_local"),
 "randomization.R"=c("sl_c5_reserved_child","sl_c5_append_slots_local"),
 "serial.R"=c("sl_c5_event_apply_local","sl_c5_checkpoint_record_local","sl_c5_seal_read_local"),
 "admission.R"=c("sl_c5_extension_admit_local","sl_c5_source_reference_local"),
 "performance.R"="sl_c5_extension_evaluate_local")
for(f in names(owners)){
 code<-parse(file=file.path(repo,"SimLang","R",f))
 defs<-vapply(as.list(code),function(v)if(is.call(v)&&as.character(v[[1L]])=="<-"&&is.symbol(v[[2L]]))as.character(v[[2L]])else "",character(1))
 for(n in owners[[f]])check(sum(defs==n)==1L&&is.function(fn(n)))
}
# Actual canonical descriptor checks; no synthetic scientific promotion.
q<-fn("sl_c4_sequence_decision")(1000L,949L)
check(q$status=="AwaitingLook"&&q$next_look==2000L&&q$set$lower_tick==9069L&&q$set$upper_tick==9737L)
check(!fn("sl_c4_population_complete")(3L,2L,2L,FALSE))
check(fn("sl_c4_population_complete")(3L,3L,3L,TRUE))
cat(sprintf("C5.10 SCOPED NATIVE RUNTIME RECONCILIATION PASS; %d focused assertions; 13 primary, 25 cross-stage, 35 RP, 88 architecture gates, 64 authority blobs and nine historical qualification receipts; no general gate promotion or freeze approval\n",k))
