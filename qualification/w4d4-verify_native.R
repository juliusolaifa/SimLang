args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
hash<-fn('sl_w1e4_hash');sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
compile<-function(s)fn('sl_w4d1_compile')(s,profile,'wave4','r1')
request<-fn('sl_w4d4_request');snapshot<-fn('sl_w4d4_snapshot');report<-fn('sl_w4d4_table')
start<-fn('sl_w4d3_start');run<-fn('sl_w4d3_run');restore<-fn('sl_w4d3_restore')
reg<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
programs<-c('BootstrapMean','PrecisionStudy');stores<-c('results/06-bootstrap','results/09-precision')
mutate<-function(x,a,b){txt<-rawToChar(x);Encoding(txt)<-'UTF-8';charToRaw(enc2utf8(sub(a,b,txt,fixed=TRUE)))}
cat('W4D4 ORIGINAL SOURCE REQUESTS AND PERSISTENT SCIENTIFIC REPORTS\n');flush.console()
for(i in 1:2){
    getsrc<-function(kind)sl_read(file.path(root,'wave4',paste0(programs[i],'.',kind,'.siml')))
    orig<-getsrc('study');ex<-getsrc('execute');rs<-getsrc('report')
    for(k0 in c('study','execute','report'))check(identical(sha(getsrc(k0)),reg$sha256[reg$program==programs[i]&reg$kind==k0]))
    original_plan<-compile(orig)
    r0<-request(ex,rs,orig,profile,original_plan,stores[i],'snapshot-001')
    check(identical(r0$columns,if(i==1L)c('R','F','U')else c('C','U'))&&identical(r0$summary,if(i==1L)NULL else'precision'))
    check(identical(r0$report_sha256,sha(rs))&&identical(r0$execute_sha256,sha(ex)))
    # Reduced outer cohort only for fixed bootstrap; adaptive schedule unchanged.
    s<-if(i==1L)mutate(orig,'replicates = 2000','replicates = 2')else orig
    p<-compile(s);h<-p$identity;path<-tempfile('w4d4-')
    start(path,p,s,profile,'wave4','r1')
    snap<-function()snapshot(path,p,s,profile,'wave4','r1')
    table0<-function(ex0=ex,rs0=rs,store=stores[i],label='snapshot-001')report(path,p,s,profile,'wave4','r1',ex0,rs0,store,label)
    q<-snap();check(q$recorded==0L&&all(vapply(q$rows,function(a)a$progress$recorded==0L,logical(1))))
    check(q$status==if(i==1L)'RosterIncomplete'else'AdaptiveInProgress')
    if(i==1L){
        z<-run(path,p,s,profile,'wave4','r1',c(1L,0L,2L));check(all(z$status[1:3]=='Recorded'))
    }else{
        z<-run(path,p,s,profile,'wave4','r1',0:1);check(all(z$status[1:2]=='Recorded'))
        z<-run(path,p,s,profile,'wave4','r1',100000L);check(z$status[100001L]=='Recorded')
    }
    q<-snap();t<-table0();check(q$recorded==3L&&q$attempts==3L&&identical(q$snapshot_id,hash(q$identity)))
    check(identical(q$identity$rows_sha256,hash(q$rows))&&identical(q$identity$ledger_tip,z$tip))
    check(identical(t$report_id,hash(t$identity))&&identical(t$identity$snapshot_id,q$snapshot_id)&&identical(t$identity$rows_sha256,hash(t$rows)))
    check(identical(t$identity$summary_sha256,hash(t$precision_summary))&&!t$scientific_admission&&!t$scientific_mcse_authorized)
    check(identical(t$identity$request$columns,r0$columns)&&identical(t$identity$request$summary,r0$summary))
    for(j in seq_along(q$rows)){
        a<-q$rows[[j]];b<-t$rows[[j]]
        check(identical(a$progress,b$progress)&&identical(a$ledger_counts,b$ledger_counts)&&identical(names(b$cells),r0$columns))
        for(k0 in seq_along(b$cells)){
            c0<-b$cells[[k0]];v<-a$performance$results[[k0]]
            check(identical(c0,list(status=v$status,value=v$value,reason=v$reason,denominator=v$denominator)))
        }
    }
    if(i==1L){
        a<-q$rows[[1L]]$performance;K<-sum(vapply(z$terminal[1:2],function(x)x$record$evidence$membership,integer(1)))
        check(a$results$R$value==K/2&&a$results$R$denominator==2L&&a$results$F$value==0)
        check(a$results$U$status=='NumericalMCSEAvailable'&&a$results$U$value==sqrt(K*(2-K)/4)&&!a$results$U$uncertainty_admitted)
        check(all(vapply(q$rows[[2L]]$performance$results,function(x)x$status=='Withheld'&&is.null(x$value),logical(1))))
        check(is.null(t$precision_summary)&&q$rows[[1L]]$progress$status=='RosterRecorded'&&q$rows[[2L]]$progress$status=='RosterIncomplete')
        check(identical(vapply(q$rows[[1L]]$receipt_inventory,function(x)x$sha256,character(1)),vapply(z$terminal[1:2],function(x)x$sha256,character(1))))
        err(table0(rs0=mutate(rs,'table(R, F, U)','table(R, U, F)')))
        err(table0(rs0=mutate(rs,'table(R, F, U)','table(R, F, U)\n    summarize(precision)')))
    }else{
        check(length(t$precision_summary)==6L&&q$status=='AdaptiveInProgress'&&q$prospective_capacity==600000L)
        check(identical(vapply(t$precision_summary,function(x)x$recorded,integer(1),USE.NAMES=FALSE),c(2L,1L,0L,0L,0L,0L)))
        check(all(vapply(t$precision_summary,function(x)x$status=='AwaitingLook'&&x$next_look==1000L&&is.null(x$last_qualified_look)&&!x$current_prefix_has_look,logical(1))))
        check(all(vapply(t$rows,function(a)all(vapply(a$cells,function(x)x$status=='Withheld'&&is.null(x$value)&&is.null(x$denominator),logical(1))),logical(1))))
        err(table0(rs0=mutate(rs,'summarize(precision)','summarize(C)')))
        err(table0(rs0=mutate(rs,'summarize(precision)','')))
        err(table0(rs0=mutate(rs,'table(C, U)','table(U, C)')))
    }
    err(table0(store='different'));err(table0(label='different'));err(table0(ex0=mutate(ex,programs[i],'WrongStudy')))
    check(fn('sl_w4d4_check')(q,path,p,s,profile,'wave4','r1'))
    check(fn('sl_w4d4_table_check')(t,path,p,s,profile,'wave4','r1',ex,rs,stores[i],'snapshot-001'))
    bad<-t;bad$rows[[1L]]$cells[[1L]]$value<-0.99;err(fn('sl_w4d4_table_check')(bad,path,p,s,profile,'wave4','r1',ex,rs,stores[i],'snapshot-001'))
    check(identical(z,restore(path,p,s,profile,'wave4','r1'))&&identical(q,snap())&&identical(t,table0()))
    cat('W4D4 PROFILE:',programs[i],'3 recorded units; native report and explicit logical labels; no implicit science\n');flush.console()
    unlink(path,recursive=TRUE)
}
# Pure report projections of conditional terminal and blocked monitor paths.
# These are not written to a ledger or represented as scientific outcomes.
cat('W4D4 PURE CONDITIONAL REPORT PROJECTION CONTROLS\n');flush.console()
ctx<-fn('sl_w4d1_compile')(s,profile,'wave4','r1')
pc<-fn('sl_w4c1_contracts')(s,profile,'wave4','r1')
sid<-ctx$identity$scenario_order[[1L]]
initial<-fn('sl_w4d3_monitor_initial_local');advance<-fn('sl_w4d3_monitor_advance_local');reconcile<-fn('sl_w4d3b_reconcile_local')
project<-fn('sl_w4d4_adaptive_local');d<-paste(rep('a',64),collapse='')
for(case in c('attained','cap','blocked')){
    st<-switch(case,attained=rep('Covered',3000L),cap=rep(c('Covered','Uncovered'),50000L),blocked=c(rep('Covered',1000L),'Unresolved'))
    m<-initial(ctx,sid);for(j in seq_along(st))m<-advance(m,j,st[[j]],d)
    a<-reconcile(ctx,sid,st,rep(d,length(st)),m);a$capacity<-100000L
    v<-project(ctx,pc,1L,a)
    check(v$results$U$status=='Withheld'&&is.null(v$results$U$value)&&!v$scientific_mcse_authorized)
    if(case=='blocked')check(v$precision$status=='UncertaintyUnavailable'&&is.null(v$results$C$value)&&!v$precision$current_prefix_has_look&&v$precision$last_qualified_look$N==1000L)
    else check(v$results$C$status=='AvailableAtConditionalStop'&&v$results$C$denominator==length(st)&&v$results$C$value==mean(st=='Covered')&&
        v$precision$status==if(case=='attained')'PrecisionAchieved'else'BudgetExhausted')
    cat('W4D4 PURE REPORT:',case,v$precision$status,'recorded',length(st),'\n')
}
# Focused compatibility of unchanged earlier report binding (no refits).
s3<-sl_read(file.path(root,'wave3','QuadraticOptimization.study.siml'))
p3<-fn('sl_w3e1_compile')(s3,profile,'wave3','r1')
ex3<-sl_read(file.path(root,'wave3','QuadraticOptimization.execute.siml'));rs3<-sl_read(file.path(root,'wave3','QuadraticOptimization.report.siml'))
r3<-fn('sl_w3e4_request')(ex3,rs3,s3,profile,p3,'results/07-optimization','snapshot-001')
check(r3$schema=='SimLang-W3E4-report-request-v0.1'&&identical(r3$columns,'R')&&identical(r3$report_sha256,sha(rs3))&&
    !('summary' %in% names(r3)))
err(fn('sl_w3e4_request')(ex3,rs3,s3,profile,p3,'results/07-optimization','snapshot-001',precision_summary=TRUE))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4D4 SCOPED NATIVE UNIFIED REPORT PASS; %d assertions; six actual records, fixed complete/incomplete and adaptive prefixes, original six source blocks, conditional terminal projection controls, report binding and replay, no full actual look or production campaign\n',k))
