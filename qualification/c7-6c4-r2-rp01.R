# C7.6C4-R2: targeted AST fixture correction; immutable C6.9 and R1 runners retained.
# Only the authorized retained_origin binding branch, optional trailing
# checkpoint_anchor and one exact registry entry change compatibility
# expectations. All historical scientific/lifecycle tests are retained.
args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C6.9 RP01 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
sha<-function(x)digest::digest(x,algo="sha256",serialize=FALSE)
check(paste(digest::digest(file=file.path(root,"c6-4-reference","package-interface.R"),algo="sha256",serialize=FALSE),"package-interface.R",sep="  ") %in% readLines(file.path(root,"c6-4-reference","SHA256SUMS")))
old<-new.env(parent=ns);sys.source(file.path(root,"c6-4-reference","package-interface.R"),old)
for(n in c("sl_read","sl_parse_source","sl_compile"))check(identical(body(fn(n)),body(old[[n]]))&&identical(formals(fn(n)),formals(old[[n]])))
# Keep exact compatibility for the pre-existing branch. Construct the
# expected body from the authenticated historical binder with precisely
# one authorized AST substitution, rather than dropping the body check.
needle<-quote(q<-sl_c6_request_local(execute_source,report_source,source,profile,v$contract,store,snapshot_label,
            summary=summary,allow_metric=identical(capability,'custom_metric')))
replacement<-quote(if(identical(capability,'retained_origin')){
            b<-sl_c7_origin_request_local(source,execute_source,report_source,profile,namespace,revision,store,snapshot_label)
            need(identical(b$plan,v$contract),'PUBLIC_ORIGIN_PLAN','exact prospective validation required')
            q<-b$identity$request
            q$origin_binding_id<-b$binding_id
        }else q<-sl_c6_request_local(execute_source,report_source,source,profile,v$contract,store,snapshot_label,
            summary=summary,allow_metric=identical(capability,'custom_metric')))
# Use the exact statement path in the authenticated historical function.
# A generic recursive call walker can delete literal NULL arguments via
# [[<- and invalidate subsequent indices. Do not traverse or rebuild any
# unrelated node. Validate the path and original statement before editing.
baseline<-body(old[["sl_bind_requests"]])
check(is.call(baseline)&&identical(baseline[[1L]],as.name("{"))&&length(baseline)==8L)
tc<-baseline[[8L]]
check(is.call(tc)&&identical(tc[[1L]],as.name("tryCatch"))&&
      is.call(tc[[2L]])&&identical(tc[[2L]][[1L]],as.name("{"))&&
      identical(tc[[2L]][[3L]],needle))
expected<-baseline
expected[[8L]][[2L]][[3L]]<-replacement
check(identical(expected[[8L]][[2L]][[3L]],replacement))
inverse<-expected;inverse[[8L]][[2L]][[3L]]<-needle
check(identical(inverse,baseline))
check(identical(body(fn("sl_bind_requests")),expected)&&identical(formals(fn("sl_bind_requests")),formals(old[["sl_bind_requests"]])))
# Negative control: a mutation outside the authorized statement cannot
# pass the exact whole-body comparator.
bad<-expected;bad[[2L]]<-quote(need<-identity)
check(!identical(body(fn("sl_bind_requests")),bad))
f0<-formals(old[["sl_execute"]]);f1<-formals(fn("sl_execute"))
check(identical(names(f1),c(names(f0),"checkpoint_anchor"))&&identical(as.list(f1)[seq_along(f0)],as.list(f0))&&is.null(f1[["checkpoint_anchor"]]))
caps<-sl_capabilities()
# Exact frozen C6 registry inventory plus the authorized 13th entry.
# Existing 12 entries must keep all public contract fields, not just count.
ids<-c('static','normal_estimation','hypothesis','prediction','composition','custom_metric','terminal_refusal',
       'quadratic','support_recovery','regression_comparison','nested_bootstrap','sequential_precision')
evidence<-c('C1.6C scoped freeze','C5.1/C5.4; W1H','C5.1/C5.4; W2H','C5.1/C5.4; W2H','C5.2; W2H',
        'C5.2/C5.3; W2H','C5.4; W2H','C5.1/C5.4; W3E','C5.1/C5.4; W3E','C5.1/C5.4; W3E',
        'C5.3/C5.9','C5.6 actual first look')
nominal<-c('none','confidence','hypothesis',rep('none',9L))
expected_caps<-setNames(lapply(seq_along(ids),function(i)list(capability=ids[[i]],nominal_metadata=nominal[[i]],
 validation_scope=if(i==1L)'static_contract_only'else'prospective_plan_only',internal_evidence=evidence[[i]],
 public_execution=i!=1L,public_reporting=i!=1L,
 execution_scope=if(i==1L)'none'else if(ids[[i]]=='sequential_precision')'explicit_ordered_batches_through_first_look_only'else'bounded_explicit_serial_batches',
 scientific_admission=FALSE)),ids)
check(identical(names(caps$validation),c(ids,"retained_origin"))&&identical(caps$validation[ids],expected_caps))
check(identical(caps$validation$retained_origin,list(capability='retained_origin',nominal_metadata='none',
 validation_scope='prospective_plan_only',internal_evidence='C7.6C2 registered origin lifecycle',public_execution=TRUE,public_reporting=TRUE,
 execution_scope='ordered_periodic_full_result_retention',scientific_admission=FALSE)))
check(length(caps$validation)==13L&&sum(vapply(caps$validation,function(v)v$public_execution,logical(1)))==12L&&caps$validation$normal_estimation$public_execution)
check(!caps$dispatch_authorized&&all(vapply(caps$validation,function(v)!v$scientific_admission,logical(1))))
check(sum(vapply(caps$validation,function(v)v$public_reporting,logical(1)))==12L&&caps$validation$normal_estimation$public_reporting)
cat("C7.6C4-R2 INTERFACE RECONCILIATION PASS: one exact binder AST substitution; original execute formals plus NULL checkpoint_anchor; all 12 frozen capability records unchanged, one exact retained_origin addition\n")
for(p0 in c("report.R","w1g-reduction.R"))
 check(paste(digest::digest(file=file.path(root,"c6-4-reference",p0),algo="sha256",serialize=FALSE),p0,sep="  ") %in% readLines(file.path(root,"c6-4-reference","SHA256SUMS")))
old_report<-new.env(parent=ns);sys.source(file.path(root,"c6-4-reference","w1g-reduction.R"),old_report)

# Construct explicit nominal metadata independently using the documented
# length-prefix identity convention and frozen register, not private functions.
key<-function(kind,id,study="NormalMean",ns="wave1",rev="r1"){
 parts<-enc2utf8(c(ns,study,id));list(kind=kind,id=paste0(paste0(nchar(parts,type="bytes"),":",parts),collapse=""),revision=rev)
}
tab<-read.delim(file.path(root,"PROCEDURE_METADATA.tsv"),colClasses="character",check.names=FALSE)
metadata<-function(s)list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=sha(s),study=key("study","study"),
 entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key("method",tab$method[i]),output=tab$output[i]),
 target=key("target",tab$target[i]),level=tab$level[i],representation=tab$representation[i],basis=tab$basis[i])))
orig<-sl_read(file.path(root,"NormalMean.study.siml"));ex<-sl_read(file.path(root,"NormalMean.execute.siml"));rs<-sl_read(file.path(root,"NormalMean.report.siml"))
store<-"results/01-normal";label<-"snapshot-001"
full<-sl_bind_requests(orig,ex,rs,"wave1","r1","normal_estimation",store,label,metadata(orig))
check(full$status=="RequestsBound"&&full$validation$contract$identity$declared_units==12000L)
check(identical(full,old$sl_bind_requests(orig,ex,rs,"wave1","r1","normal_estimation",store,label,metadata(orig))))
check(full$validation$readiness=="RegisteredPublicLifecycleNotAuthorized"&&!full$dispatch_authorized)
txt<-rawToChar(orig);Encoding(txt)<-"UTF-8";src<-charToRaw(enc2utf8(sub("replicates = 2000","replicates = 2",txt,fixed=TRUE)))
md<-metadata(src)
b<-sl_bind_requests(src,ex,rs,"wave1","r1","normal_estimation",store,label,md)
check(b$status=="RequestsBound"&&b$validation$contract$identity$declared_units==12L)
check(identical(b,old$sl_bind_requests(src,ex,rs,"wave1","r1","normal_estimation",store,label,md)))
check(identical(sl_bind_requests(src,ex,rs,"wave1","r1","normal_estimation","wrong",label,md),
    old$sl_bind_requests(src,ex,rs,"wave1","r1","normal_estimation","wrong",label,md)))
err(sl_execute(src,ex,rs,"wave1","r1","normal_estimation",store,label,path,"start",md,checkpoint_anchor=list(recorded=100L,sha256=paste(rep("0",64),collapse=""))),"PUBLIC_ORIGIN_ANCHOR")
check(!identical(b$request_id,full$request_id))
path<-tempfile("c6-3-public-")
call<-function(action,slots=NULL,retry=FALSE,reason=NULL,p=path,s=src,e=ex,r=rs,m=md,cap="normal_estimation",st=store,lab=label)
 sl_execute(s,e,r,"wave1","r1",cap,st,lab,p,action,m,slots,retry,reason)
err(call("start",cap="parallel"),"PUBLIC_EXECUTION_SCOPE")
err(call("start",slots=0L),"PUBLIC_EXECUTION_SLOTS")
err(call("start",st="wrong"),"PUBLIC_EXECUTION_BINDING")
check(!file.exists(path))
s<-call("start")
check(s$status=="Incomplete"&&s$declared==12L&&s$recorded==0L&&s$attempts==0L&&s$sequence==0L)
check(all(s$state$status=="Pending")&&!s$scientific_admission&&!s$dispatch_authorized)
check(identical(sort(list.files(path)),c("binding.rds","ledger")))
binding_bytes<-readBin(file.path(path,"binding.rds"),"raw",n=file.info(file.path(path,"binding.rds"))$size)
inventory<-function()setNames(vapply(list.files(path,recursive=TRUE,full.names=TRUE),function(f)digest::digest(file=f,algo="sha256",serialize=FALSE),character(1)),list.files(path,recursive=TRUE))
initial<-inventory()
report<-function(p=path,r=rs,lab=label)sl_report(src,ex,r,"wave1","r1","normal_estimation",store,lab,p,md)
cols<-c("R","C\u2081","C\u2082","\u0394","U")
r0<-report()
check(r0$status=="PerformanceIncomplete"&&r0$recorded==0L&&identical(r0$columns,cols)&&length(r0$rows)==6L)
for(row in r0$rows)for(cell in row$cells)check(cell$status=="Withheld"&&is.null(cell$value)&&is.null(cell$denominator))
check(identical(r0,report())&&identical(initial,inventory()))

err(call("start"),"PUBLIC_STORE_PATH")
err(call("run"),"PUBLIC_EXECUTION_SLOTS")
err(call("run",c(0L,0L)),"PUBLIC_EXECUTION_SLOTS")
err(call("run",12L),"FULL_PLAN_SLOT")
err(call("run",0L,retry=TRUE),"LEDGER_SELECTION")
check(identical(initial,inventory()))
# Run public selected units, then restore using only source and explicit path.
s<-call("run",5:0)
check(s$recorded==6L&&s$attempts==6L&&s$sequence==12L&&s$status=="Incomplete")
check(identical(s$state,call("restore")$state))
saved<-inventory()
mid<-report()
check(mid$recorded==6L&&mid$status=="PerformanceIncomplete"&&mid$operational_status=="Incomplete")
for(i in seq_along(mid$rows))for(cell in mid$rows[[i]]$cells)
 check(if(i<=3L)cell$status=="Available"&&cell$denominator==2L else cell$status=="Withheld"&&is.null(cell$value))
check(identical(saved,inventory()))

err(call("run",0L),"LEDGER_SELECTION")
err(call("restore",retry=TRUE),"PUBLIC_EXECUTION_RETRY")
err(call("recover",reason="not active"),"LEDGER_ACTIVE")
check(identical(saved,inventory()))
# Deliberate crash-boundary fixture ONLY: inject one valid begin event via
# the frozen internal ledger constructor, then recover/retry through public API.
plan<-b$validation$contract
fn("sl_w1g3_append_local")(file.path(path,"ledger"),plan,s$state,"begin",6L,1L,list(retry=FALSE))
active<-call("restore")
check(active$status=="ActiveAttempt"&&identical(active$active,list(slot=6L,attempt=1L)))
ar<-report();check(ar$operational_status=="ActiveAttempt"&&identical(ar$active,active$active)&&ar$ledger_counts[["Running"]]==1L)

err(call("run",7L),"LEDGER_SELECTION")
rec<-call("recover",reason="qualification_interrupted_attempt")
check(rec$status=="Interrupted"&&rec$counts[["Interrupted"]]==1L&&rec$recorded==6L)
rr<-report();check(rr$operational_status=="Interrupted"&&rr$ledger_counts[["Interrupted"]]==1L&&rr$recorded==6L)

err(call("run",6L),"LEDGER_SELECTION")
s<-call("run",6L,retry=TRUE)
check(s$recorded==7L&&s$attempts==8L)
s<-call("run",7:11)
check(s$status=="CompleteRecorded"&&s$recorded==12L&&s$attempts==13L&&s$sequence==26L)
check(all(s$state$status=="Recorded")&&s$state$attempts[7L]==2L&&!s$scientific_admission)
check(identical(saved,inventory()[names(saved)]))
a<-call("audit",c(0L,11L))
check(identical(a$audited_slots,c(0L,11L))&&identical(a$state,s$state))
complete<-inventory();check(identical(call("restore")$state,s$state))
out<-report()
check(out$status=="PerformanceAvailable"&&out$operational_status=="CompleteRecorded"&&out$recorded==12L&&out$attempts==13L)
check(identical(out$identity$snapshot_custody,"unsealed_current_view_not_named_historical_restore")&&
 !out$scientific_admission&&!out$dispatch_authorized&&!out$ideal_law_exactness)
check(!identical(mid$report_id,out$report_id)&&identical(out,report())&&identical(complete,inventory()))
check(identical(mid$rows[1:3],out$rows[1:3]))
profile<-fn("sl_installed_profile")()
check(identical(out$snapshot,old_report$sl_w1g4_snapshot(file.path(path,"ledger"),plan,src,profile,"wave1","r1",md)))
# Independently reconstruct the represented Normal data using native R's
# L'Ecuyer streams and the registered two-uniform transform. This checks
# SD, quantiles, both intervals and all five reported cells, not just
# arithmetic over SimLang-produced membership flags.
reference<-function(){
 prior<-seed();k0<-RNGkind()
 on.exit({do.call(RNGkind,as.list(k0));if(is.null(prior)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",prior,.GlobalEnv)},add=TRUE)
 RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get(".Random.seed",.GlobalEnv)
 ans<-list()
 for(n in c(20L,50L,100L))for(mu in c(0,1))for(j in 1:2){
  assign(".Random.seed",state,.GlobalEnv);u<-runif(2L*n);state<-parallel::nextRNGStream(state)
  x<-mu+2*(sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos((2*pi)*u[seq.int(2L,2L*n,2L)]))
  m<-mean(x);se<-sd(x)/sqrt(n);a<-m+c(-1,1)*qt(.975,n-1L)*se;z<-m+c(-1,1)*qnorm(.975)*se
  ans[[length(ans)+1L]]<-list(n=n,mu=mu,m=m,student=a,normal=z,A=as.double(a[1L]<=mu&&mu<=a[2L]),C=as.double(z[1L]<=mu&&mu<=z[2L]))
 }
 ans
}
ref<-reference()
close<-function(a,b)isTRUE(all.equal(unname(a),unname(b),tolerance=5e-12,check.attributes=FALSE))
decode<-fn("sl_a4_unhex")
for(i in seq_len(6L)){
 ix<-(2L*i-1L):(2L*i);row<-out$rows[[i]];r<-ref[ix];cells<-row$cells
 check(identical(names(cells),cols)&&row$declared==2L&&row$recorded==2L)
 A<-vapply(r,function(v)v$A,numeric(1));C<-vapply(r,function(v)v$C,numeric(1))
 er<-vapply(r,function(v)v$m-v$mu,numeric(1))
 v<-c(sqrt(mean(er^2)),mean(A),mean(C),mean(A-C),sd(A-C)/sqrt(2))
 for(j in seq_along(cells)){
  q<-cells[[j]]
  check(q$status=="Available"&&q$denominator==2L&&q$available==2L&&close(q$value,v[j]))
 }
 for(j in seq_along(ix)){
  z<-s$state$terminal[[ix[j]]];u<-r[[j]]
  check(close(decode(z$rows[[1L]]$estimate_bits),u$m)&&close(decode(z$rows[[3L]]$estimate_bits),u$m))
  check(close(vapply(z$rows[[2L]]$interval_bits,decode,numeric(1)),u$student))
  check(close(vapply(z$rows[[4L]]$interval_bits,decode,numeric(1)),u$normal))
  check(u$student[1L]<=u$normal[1L]&&u$student[2L]>=u$normal[2L]&&u$A>=u$C)
 }
 check(close(cells[[4L]]$joint$sample_covariance,cov(cbind(A,C))))
 check(cells$U$uncertainty$applicability=="ApplicableUnderRegisteredModelAssumption"&&
  cells$U$uncertainty$admitted&&!cells$U$uncertainty$population_zero_variance_established)
 cat("C6.4 INDEPENDENT REPORT:",i,"n",r[[1L]]$n,"RMSE",format(v[1L],digits=12),"C1",v[2L],"C2",v[3L],"difference",v[4L],"MCSE",v[5L],"\n")
}
check(identical(complete,inventory()))

err(call("run",11L),"LEDGER_SELECTION")
check(identical(complete,inventory()))
# Fresh direct legacy execution on same reduced plan, independent event
# attempt order: retained scientific receipts must agree exactly.
profile<-fn("sl_installed_profile")();direct<-tempfile("c6-3-direct-")
fn("sl_w1g3_start")(direct,plan,src,profile,"wave1","r1",md)
d<-fn("sl_w1g3_run")(direct,plan,src,profile,"wave1","r1",md,0:11)
check(identical(s$state$terminal,d$terminal)&&all(d$attempts==1L)&&d$sequence==24L)
# Relocation with explicit path preserves identity; no implicit path
# construction from native logical store. Wrong request must not restore.
moved<-paste0(path,"-relocated");check(file.rename(path,moved))
check(identical(call("restore",p=moved)$state,s$state))
check(identical(out,report(p=moved)))
changed<-charToRaw(sub("snapshot-001","snapshot-002",rawToChar(rs),fixed=TRUE))
err(call("restore",p=moved,r=changed,lab="snapshot-002"),"PUBLIC_STORE_BINDING")
err(report(p=moved,r=changed,lab="snapshot-002"),"PUBLIC_STORE_BINDING")
f<-file.path(moved,"binding.rds");bad<-readRDS(f);bad$binding_id<-paste(rep("0",64L),collapse="")
saveRDS(bad,f);err(call("restore",p=moved),"PUBLIC_STORE_BINDING");err(report(p=moved),"PUBLIC_STORE_BINDING")
writeBin(binding_bytes,f);check(identical(call("restore",p=moved)$state,s$state))
check(identical(before,seed())&&identical(kind,RNGkind()))
unlink(c(moved,direct),recursive=TRUE)
cat(sprintf("C7.6C4-R2 RP01 INTEGRATED PUBLIC SCIENTIFIC REPORT PASS; %d focused assertions; 12 actual reduced units, six scenarios, 30 independent R evaluation references and interval/estimate parity, nesting, withheld incomplete cells, operational interruption, current-view identity, unchanged evidence, C6.3 lifecycle regression; no full campaign or historical snapshot claim\n",k))
