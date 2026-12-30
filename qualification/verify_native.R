args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.6 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns);f<-file.path(root,"c5-6-reference","w4d-ledger.R")
check(identical(paste(digest::digest(file=f,algo="sha256",serialize=FALSE),"w4d-ledger.R",sep="  "),readLines(file.path(dirname(f),"SHA256SUMS"))))
sys.source(f,old)
profile<-fn("sl_installed_profile")()
src<-sl_read(file.path(root,"wave4","PrecisionStudy.study.siml"))
p<-fn("sl_w4d1_compile")(src,profile,"wave4","r1");h<-p$identity
ctx<-fn("sl_w4d2_context_local")(p,src,profile,"wave4","r1")
check(h$declared_units==600000L&&h$declared_minimum==6000L&&h$declared_streams==600000L)
check(h$roster_per_scenario==100000L&&length(h$scenario_order)==6L)
pr<-fn("sl_c4_sequence_procedure")()
check(identical(pr$looks,as.list(seq.int(1000L,100000L,1000L)))&&pr$width_goal_ticks==100L)
sid<-h$scenario_order[[1L]]
path<-tempfile("c5-6-first-look-");s<-fn("sl_w4d3_start")(path,p,src,profile,"wave4","r1")
restore<-function()fn("sl_w4d3_restore")(path,p,src,profile,"wave4","r1")
run<-function(through,scenario=sid)fn("sl_c5_first_look_run")(path,p,src,profile,"wave4","r1",scenario,through)
snapshot<-fn("sl_w4d3b_snapshot_local");hash<-fn("sl_w1e4_hash")
check(err(run(1001L))&&err(run(1L,"foreign"))&&identical(s,restore()))
t0<-proc.time()[["elapsed"]]
cat("C5.6 ACTUAL FIRST LOOK START: one scenario, unchanged maximum 100000 per scenario; 1000 actual outer units\n");flush.console()
s<-run(24L)
check(sum(s$status=="Recorded")==24L&&s$sequence==48L&&identical(s,restore()))
a<-snapshot(s,p)$rows[[1L]]
check(a$recorded==24L&&a$next_look==1000L&&!a$current_prefix_has_look&&is.null(a$last_qualified_look))
check(err(run(24L)))
# Interrupted begin with no scientific invocation; recover and retry explicitly.
app<-fn("sl_w4d3_append_local")
s<-app(path,p,ctx,s,"begin",24L,1L,list(retry=FALSE))
check(err(run(25L)))
s<-fn("sl_w4d3_recover")(path,p,src,profile,"wave4","r1","qualification_fixture")
check(s$status[25L]=="Interrupted"&&err(run(25L)))
s<-fn("sl_w4d3_run")(path,p,src,profile,"wave4","r1",24L,TRUE)
check(s$status[25L]=="Recorded"&&s$attempts[25L]==2L)
prefix<-s$terminal[1:25]
cat("C5.6 ACTUAL PREFIX: 25 units, one interrupted attempt, resuming to registered first look\n");flush.console()
s<-run(1000L)
if(sum(s$status=="Recorded")!=1000L)stop("actual look incomplete; recorded=",sum(s$status=="Recorded"),"; sequence=",s$sequence)
check(identical(s$terminal[1:25],prefix)&&is.null(s$active))
check(identical(which(s$status=="Recorded"),1:1000)&&sum(s$attempts)==1001L&&s$sequence==2002L)
check(all(s$status[-(1:1000)]=="Pending")&&all(s$attempts[-(1:1000)]==0L))
check(err(run(1000L))&&err(run(1001L)))
cat("C5.6 ACTUAL EXECUTION COMPLETE:",proc.time()[["elapsed"]]-t0,"seconds; restoring and reconciling\n");flush.console()
z<-restore();check(identical(s,z))
a<-snapshot(z,p);m<-a$rows[[1L]]
check(m$recorded==1000L&&m$resolved_prefix==1000L&&length(m$look_history)==1L&&m$current_prefix_has_look)
check(all(vapply(a$rows[-1L],function(v)v$recorded==0L&&v$next_look==1000L,logical(1))))
rr<-z$terminal[1:1000]
# Independent membership arithmetic on actual represented operands and
# full exact integer grid inversion, not the production binary search.
decode<-fn("sl_a4_unhex")
rows<-lapply(seq_along(rr),function(j){
 q<-rr[[j]];r<-q$record;e<-r$evidence
 check(identical(q$sha256,hash(r))&&identical(r$slot,j-1L)&&identical(r$unit$replicate,j))
 check(identical(r$unit$scenario,sid)&&identical(r$streams[[1L]]$slot,j-1L))
 check(e$state %in% c("Covered","Uncovered")&&!r$scientific_admission&&!r$dispatch_authorized)
 v<-as.integer(decode(e$lower_bits)<=decode(e$truth_bits)&&decode(e$truth_bits)<=decode(e$upper_bits))
 check(identical(v,e$membership))
 data.frame(replicate=j,slot=j-1L,attempts=z$attempts[j],membership=v,state=e$state,
  lower_bits=e$lower_bits,upper_bits=e$upper_bits,truth_bits=e$truth_bits,
  receipt_sha256=q$sha256,observation_sha256=e$observation_sha256,stringsAsFactors=FALSE)
})
tab<-do.call(rbind,rows);K<-as.integer(sum(tab$membership));N<-1000L
j<-as.double(0:10000);d<-10*as.double(K)-j
good<-j[1000*(d*d-60*abs(d))<=18*j*(10000-j)]
L<-as.integer(max(0,min(good)-1));U<-as.integer(min(10000,max(good)+1))
expected<-if(U-L<=100L)"PrecisionAchieved"else"AwaitingLook"
check(m$covered==K&&m$last_qualified_look$lower_tick==L&&m$last_qualified_look$upper_tick==U)
check(m$status==expected&&identical(m$last_qualified_look,fn("sl_c4_sequence_decision")(N,K)$set))
check(identical(m$next_look,if(expected=="AwaitingLook")2000L else NULL))
check(m$mcse$status=="Withheld"&&!m$scientific_admission&&!m$stopping_authorized&&!a$dispatch_authorized)
if(expected=="AwaitingLook")check(m$point$status=="Withheld"&&is.null(m$point$value))
# Existing explicit selected scientific replay; no 1000-unit rerun.
for(slot in c(0L,24L,999L))check(identical(rr[[slot+1L]],fn("sl_w4d2_core_local")(p,ctx,profile,slot)))
for(slot in c(0L,999L,100000L,599999L))check(identical(fn("sl_w4d3_location_local")(p,slot),old$sl_w4d3_location_local(p,slot)))
bad<-z;bad$monitors[[1L]]$covered<-K-1L;check(err(snapshot(bad,p)))
bad<-z;bad$terminal[1000L]<-list(NULL);check(err(snapshot(bad,p)))
# Actual report projection, not stopped fixed-time MCSE.
report<-fn("sl_w4d4_snapshot_local")(z,p,ctx)
check(report$recorded==1000L&&report$attempts==1001L&&!report$scientific_admission&&!report$scientific_mcse_authorized)
check(identical(report$rows[[1L]]$performance$precision,m))
# Pure boundary/blocked controls (not fabricated scientific evidence).
d0<-paste(rep("a",64L),collapse="");advance<-fn("sl_w4d3_monitor_advance_local")
b<-fn("sl_w4d3_monitor_initial_local")(p,sid)
b<-advance(b,1L,"Unresolved",d0)
check(b$status=="UncertaintyUnavailable"&&is.null(b$next_look)&&err(advance(b,2L,"Covered",d0)))
check(fn("sl_c4_sequence_decision")(100000L,50000L)$status=="BudgetExhausted")
check(fn("sl_c4_sequence_decision")(30000L,28760L)$status=="PrecisionAchieved")
check(identical(before,seed())&&identical(kind,RNGkind()))
write.table(tab,"c5-6-first-look.tsv",sep="\t",row.names=FALSE,quote=FALSE)
saveRDS(list(plan_id=p$plan_id,source_sha256=h$source_sha256,scenario=sid,header=z$header,
 sequence=z$sequence,tip=z$tip,receipts=rr,monitor=m), "c5-6-first-look.rds",version=3,compress=FALSE)
cat("C5.6 FIRST LOOK EVIDENCE SHA256:",digest::digest(file="c5-6-first-look.tsv",algo="sha256",serialize=FALSE),digest::digest(file="c5-6-first-look.rds",algo="sha256",serialize=FALSE),"\n")
cat("C5.6 ACTUAL FIRST LOOK: N",N,"K",K,"lower tick",L,"upper tick",U,"width ticks",U-L,"status",m$status,"next",if(is.null(m$next_look))"NONE"else m$next_look,"; 1001 attempts; 2002 events; other five scenarios untouched; conditional only\n")
unlink(path,recursive=TRUE)
cat(sprintf("C5.6 SCOPED NATIVE ACTUAL FIRST LOOK PASS; %d focused assertions; actual source-bound 1000-unit persistent prefix, explicit interruption/retry, structural restoration, independent membership and grid inversion, selected scientific replay, retained evidence; no full adaptive campaign or scientific stop authorization\n",k))
