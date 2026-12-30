args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));k<-0L
check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6D assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind();profile<-fn("sl_installed_profile")()
read4<-function(n)sl_read(file.path(root,"wave4",n))
src<-read4("PrecisionStudy.study.siml");ex<-read4("PrecisionStudy.execute.siml");rp<-read4("PrecisionStudy.report.siml")
store<-"results/09-precision";label<-"snapshot-001";cap<-"sequential_precision";path<-tempfile("c7-6d-")
call<-function(action,slots=NULL,retry=FALSE,reason=NULL,capability=cap)sl_execute(src,ex,rp,"wave4","r1",capability,store,label,path,action,slots=slots,retry=retry,reason=reason)
report<-function()sl_report(src,ex,rp,"wave4","r1",cap,store,label,path)
b<-sl_bind_requests(src,ex,rp,"wave4","r1",cap,store,label);check(b$status=="RequestsBound"&&identical(b$request$summary,"precision"))
p<-b$validation$contract;h<-p$identity;sid<-h$scenario_order[[1L]]
check(h$declared_units==600000L&&h$declared_minimum==6000L&&length(h$scenario_order)==6L&&h$roster_per_scenario==100000L)
pr<-fn("sl_c4_sequence_procedure")()
check(identical(pr$looks,as.list(seq.int(1000L,100000L,1000L)))&&pr$width_goal_ticks==100L&&pr$level$numerator==95L&&pr$level$denominator==100L)
check(identical(sl_capabilities()$validation[[cap]]$execution_scope,"explicit_ordered_batches_or_one_registered_next_look"))
z<-call("start");check(z$recorded==0L&&z$declared==600000L)
err(call("run_look",c(999L,1999L)),"PUBLIC_NEXT_LOOK")
err(call("run_look",999L,capability="normal_estimation"),"PUBLIC_NEXT_LOOK")
err(call("run_look",1999L),"PREC_NEXT_LOOK")
err(call("run",1000L),"W4_LEDGER_PREFIX")
err(call("run_look",999L,retry=TRUE),"PUBLIC_EXECUTION_RETRY")
check(identical(z$state,call("restore")$state))
cat("C7.6D ACTUAL FIRST LOOK START: original one-scenario 1000-unit prefix\n");flush.console()
t0<-proc.time()[["elapsed"]]
z<-call("run_look",999L)
check(z$recorded==1000L&&z$sequence==2000L&&z$attempts==1000L&&is.null(z$active))
prefix<-z$state$terminal[1:1000];m1<-z$state$monitors[[1L]]
check(m1$status=="AwaitingLook"&&m1$next_look==2000L&&length(m1$history)==1L&&m1$covered==949L)
r1<-report();check(r1$recorded==1000L&&identical(r1$columns,c("C","U"))&&r1$status=="AdaptiveInProgress"&&r1$summary[[1L]]$next_look==2000L)
check(r1$rows[[1L]]$cells$C$status=="Withheld"&&is.null(r1$rows[[1L]]$cells$C$denominator)&&r1$rows[[1L]]$cells$U$status=="Withheld")
cat("C7.6D FIRST LOOK:",m1$recorded,m1$covered,m1$last_qualified_look$lower_tick,m1$last_qualified_look$upper_tick,m1$status,"elapsed",proc.time()[["elapsed"]]-t0,"\n");flush.console()
err(call("run_look",999L),"PREC_NEXT_LOOK")
err(call("run_look",2999L),"PREC_NEXT_LOOK")
err(call("run",1001L),"W4_LEDGER_PREFIX")
check(identical(z$state,call("restore")$state))
# Explicit begin without realization, exercise actual public recovery/retry at second-look entry.
ctx<-fn("sl_w4d2_context_local")(p,src,profile,"wave4","r1")
s<-fn("sl_w4d3_append_local")(file.path(path,"ledger"),p,ctx,z$state,"begin",1000L,1L,list(retry=FALSE))
check(identical(call("restore")$state,s))
err(call("run_look",1999L),"W4_LEDGER_PREFIX")
rec<-call("recover",reason="qualification_interrupted_second_look")
check(rec$status=="Interrupted"&&rec$recorded==1000L)
err(call("run_look",1999L),"W4_LEDGER_PREFIX")
z<-call("run",1000L,retry=TRUE);check(z$recorded==1001L&&z$state$attempts[1001L]==2L)
z<-call("run",1001:1003);check(z$recorded==1004L&&z$state$monitors[[1L]]$next_look==2000L)
cat("C7.6D ACTUAL SECOND LOOK START: 1004 recorded, original next look 2000\n");flush.console()
z<-call("run_look",1999L);s<-z$state
check(z$recorded==2000L&&z$sequence==4002L&&z$attempts==2001L&&is.null(z$active))
check(identical(s$terminal[1:1000],prefix)&&identical(which(s$status=="Recorded"),1:2000)&&all(s$status[-(1:2000)]=="Pending"))
check(identical(s,call("restore")$state))
m2<-s$monitors[[1L]];check(length(m2$history)==2L&&identical(m2$history[[1L]],m1$history[[1L]])&&m2$recorded==2000L)
r2<-report();check(r2$recorded==2000L&&r2$attempts==2001L&&r2$prospective_capacity==600000L&&r2$report_id!=r1$report_id)
check(identical(r2$summary[[1L]]$look_history,m2$history)&&all(vapply(r2$summary[-1L],function(q)q$recorded==0L&&q$next_look==1000L,logical(1))))
check(!r2$scientific_admission&&!r2$dispatch_authorized&&!r2$ideal_law_exactness)
# Independent integer full-grid inversion at arbitrary original look N.
grid<-function(N,K){
 j<-as.double(0:10000);m<-as.double(N)/1000;d<-10*as.double(K)-m*j
 good<-j[1000*(d*d-60*abs(d))<=18*m*j*(10000-j)]
 L<-as.integer(max(0,min(good)-1));U<-as.integer(min(10000,max(good)+1))
 status<-if(U-L<=100L)"PrecisionAchieved"else if(N==100000L)"BudgetExhausted"else"AwaitingLook"
 list(N=N,K=K,L=L,U=U,width=U-L,status=status,next_look=if(status=="AwaitingLook")N+1000L else NULL)
}
dec<-fn("sl_a4_unhex");hash<-fn("sl_w1e4_hash")
tab<-do.call(rbind,lapply(seq_len(2000L),function(i){
 q<-s$terminal[[i]];a<-q$record;e<-a$evidence
 check(identical(q$sha256,hash(a))&&identical(a$slot,i-1L)&&identical(a$unit$replicate,i)&&identical(a$unit$scenario,sid))
 check(e$state %in% c("Covered","Uncovered")&&!a$scientific_admission&&!a$dispatch_authorized)
 v<-as.integer(dec(e$lower_bits)<=dec(e$truth_bits)&&dec(e$truth_bits)<=dec(e$upper_bits))
 check(identical(v,e$membership))
 data.frame(replicate=i,slot=i-1L,attempts=s$attempts[i],membership=v,lower_bits=e$lower_bits,upper_bits=e$upper_bits,truth_bits=e$truth_bits,receipt_sha256=q$sha256,stringsAsFactors=FALSE)
}))
looktab<-do.call(rbind,lapply(c(1000L,2000L),function(N){
 K<-as.integer(sum(tab$membership[seq_len(N)]));g<-grid(N,K);a<-m2$history[[N%/%1000L]]
 check(a$N==N&&a$K==K&&a$set$lower_tick==g$L&&a$set$upper_tick==g$U&&a$set$width_ticks==g$width&&a$disposition==g$status)
 data.frame(N=N,K=K,lower_tick=g$L,upper_tick=g$U,width_ticks=g$width,status=g$status,next_look=if(is.null(g$next_look))NA_integer_ else g$next_look)
}))
check(m2$status==looktab$status[2L]&&identical(m2$next_look,if(is.na(looktab$next_look[2L]))NULL else looktab$next_look[2L]))
check(r2$rows[[1L]]$cells$U$status=="Withheld"&&is.null(r2$rows[[1L]]$cells$U$value)&&is.null(r2$rows[[1L]]$cells$U$denominator))
if(m2$status=="AwaitingLook")check(r2$rows[[1L]]$cells$C$status=="Withheld"&&is.null(r2$rows[[1L]]$cells$C$value))
# Selected scientific replay and separately constructed native R stream reference.
audit<-call("audit",c(0L,999L,1000L,1999L));check(identical(audit$state,s))
reference<-function(){
 prior<-seed();oldkind<-RNGkind()
 on.exit({do.call(RNGkind,as.list(oldkind));if(is.null(prior)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",prior,.GlobalEnv)},add=TRUE)
 RNGkind("L'Ecuyer-CMRG");set.seed(2026L);st<-get(".Random.seed",.GlobalEnv)
 for(i in seq_len(2000L)){
   if(i %in% c(1L,1000L,1001L,2000L)){
      assign(".Random.seed",st,.GlobalEnv);u<-runif(40L);x<-2*sqrt(-2*log(u[seq(1,40,2)]))*cos(2*pi*u[seq(2,40,2)])
      w<-qt(.975,19)*sd(x)/sqrt(20);e<-s$terminal[[i]]$record$evidence
      check(isTRUE(all.equal(c(dec(e$lower_bits),dec(e$upper_bits)),mean(x)+c(-1,1)*w,tolerance=5e-12,check.attributes=FALSE)))
   }
   st<-parallel::nextRNGStream(st)
 }
}
reference()
err(call("run_look",1999L),"PREC_NEXT_LOOK");err(call("run_look",3999L),"PREC_NEXT_LOOK")
check(identical(s,call("restore")$state))
# Conditional controls only: no fake persisted receipts or actual terminal claim.
for(pair in list(c(30000L,28760L),c(100000L,50000L),c(100000L,100000L))){
 N<-pair[[1L]];K<-pair[[2L]];g<-grid(N,K);d<-fn("sl_c4_sequence_decision")(N,K)
 check(d$status==g$status&&d$set$lower_tick==g$L&&d$set$upper_tick==g$U&&identical(d$next_look,g$next_look))
}
d0<-paste(rep("a",64),collapse="");advance<-fn("sl_w4d3_monitor_advance_local")
for(state in c("Unresolved","TerminalScientificFailure","ValidReferenceUnavailable")){
 q<-fn("sl_w4d3_monitor_initial_local")(p,sid);q<-advance(q,1L,state,d0)
 check(q$status=="UncertaintyUnavailable"&&is.null(q$next_look)&&q$first_unresolved$replicate==1L)
 err(advance(q,2L,"Covered",d0),"W4_MONITOR_PREFIX")
}
# Actual selected hypothetical ordered block histories, not admitted evidence.
terminal_control<-function(ones){
 contract<-p$native$sequence;tip<-hash(list(contract_id=contract$contract_id,scenario=sid,scope="W4C3-ordered-prefix-r1"))
 blocks<-list();K<-0L
 for(N in seq.int(1000L,100000L,1000L)){
   states<-c(rep("Covered",ones),rep("Uncovered",1000L-ones))
   b<-fn("sl_w4c3_block_local")(contract$contract_id,sid,tip,N-999L,states);blocks[[length(blocks)+1L]]<-b;tip<-b$sha256;K<-K+ones
   g<-grid(N,K);if(g$status!="AwaitingLook")break
 }
 q<-fn("sl_w4c3_restore_local")(contract,sid,blocks)
 check(q$identity$status==g$status&&q$identity$recorded==g$N&&q$point$denominator==g$N&&q$point$value==g$K/g$N&&q$mcse$status=="Withheld"&&!q$stopping_authorized&&!q$scientific_admission)
 check(length(q$history)==g$N/1000L)
 err(fn("sl_w4c3_append_local")(q,contract,sid,g$N+1L,"Covered"))
 g$status
}
check(terminal_control(1000L)=="PrecisionAchieved"&&terminal_control(500L)=="BudgetExhausted")
check(identical(before,seed())&&identical(kind,RNGkind()))
write.table(looktab,"c7-6d-looks.tsv",sep="\t",row.names=FALSE,quote=FALSE)
write.table(tab,"c7-6d-membership.tsv",sep="\t",row.names=FALSE,quote=FALSE)
saveRDS(list(plan_id=p$plan_id,source_sha256=h$source_sha256,header=s$header,scenario=sid,sequence=s$sequence,tip=s$tip,receipts=s$terminal[1:2000],monitor=m2,look_summary=looktab),"c7-6d-receipts.rds",version=3)
cat("C7.6D ACTUAL LOOKS:\n");print(looktab,row.names=FALSE)
cat("C7.6D evidence hashes:",vapply(c("c7-6d-looks.tsv","c7-6d-membership.tsv","c7-6d-receipts.rds"),function(f)digest::digest(file=f,algo="sha256",serialize=FALSE),character(1)),"\n")
unlink(path,recursive=TRUE)
cat(sprintf("C7.6D SCOPED NATIVE ADAPTIVE LATER-LOOK PASS; %d focused assertions; 2000 actual original-scenario units, first and second registered looks, independent exact grid and membership references, later interruption/retry and selected replay; pure precision/cap/unresolved controls only; no actual terminal campaign, general stop authorization or stopped MCSE\n",k))
