args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind();hash<-fn('sl_w1e4_hash')
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
programs<-c('MeanTests','FuturePrediction','ComposedMean','CustomMetric','FailureAware')
caps<-c('hypothesis','prediction','composition','custom_metric','terminal_refusal')
native_names<-c('sl_w2b3_plan','sl_w2c2_plan','sl_w2d2_plan','sl_w2e2_plan','sl_w2f2_plan')
reg<-read.delim(file.path(root,'wave2','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
tab<-read.delim(file.path(root,'wave2','MeanTests.nominal.tsv'),colClasses='character',check.names=FALSE)
key<-function(study,kind,id)fn('sl_key')(kind,fn('sl_i3_path')('wave2',study,id),'r1')
metadata<-function(src,study='MeanTests')list(schema='SimLang-W2B1-metadata-v0.1',source_sha256=sha(src),study=key(study,'study','study'),
    entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key(study,'method',tab$method[i]),output=tab$output[i]),
        target=key(study,'target',tab$target[i]),level=tab$level[i],rule=tab$rule[i],boundary=tab$boundary[i])))
compile<-function(s,m=NULL)fn('sl_w2g1_compile')(s,profile,'wave2','r1',m)
select<-function(p,s,slots,m=NULL)fn('sl_w2g1_select')(p,s,profile,'wave2','r1',slots,m)
project<-fn('sl_w2g1_task_local')
execute<-function(p,s,slots,m=NULL)fn('sl_w2g2_execute')(p,s,profile,'wave2','r1',slots,m)
decode<-fn('sl_a4_unhex');close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
context<-function(p,s,m=NULL)fn('sl_w2g2_context_local')(p,s,profile,'wave2','r1',m)
native<-function(p,c,s,k)fn('sl_w2g2_native_local')(p,c,s,profile,k)
compact<-fn('sl_w2g2_compact_local')
reference<-function(i){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    draw<-function(n,mu,sigma){
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        state<<-parallel::nextRNGStream(state)
        mu+sigma*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
    }
    lapply(0:3,function(k){
        mu<-if(k<2L)0 else if(i==1L).2 else 1
        x<-draw(20L,mu,if(i==1L)1 else 2)
        y<-if(i==2L)draw(1L,mu,2)else NULL
        m<-mean(x);sd0<-sd(x);ci<-m+c(-1,1)*qt(.975,19)*sd0/sqrt(20)
        list(mu=mu,x=x,y=y,m=m,sd=sd0,ci=ci,covered=as.integer(ci[1]<=mu&&mu<=ci[2]),
             stat=c(sqrt(20)*m/sd0,sqrt(20)*m),crit=c(qt(.975,19),qnorm(.975)))
    })
}
# New reporting path uses the qualified ledger, not scientific re-execution.
start<-fn('sl_w2g3_start');run<-fn('sl_w2g3_run');snapshot<-fn('sl_w2g4_snapshot');verify<-fn('sl_w2g4_check')
oldruns<-c('sl_w2b3_run','sl_w2c3_run','sl_w2d3_run','sl_w2e4_run','sl_w2f4_run')
cat('W2G4 FIVE PROFILE PERSISTENT REPORTS AND INDEPENDENT REFERENCES\n');flush.console()
for(i in seq_along(programs)){
    s<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.study.siml')))
    check(identical(sha(s),reg$sha256[reg$program==programs[[i]]&reg$kind=='study']))
    txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
    s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
    m<-if(i==1L)metadata(s)else NULL;p<-compile(s,m);path<-tempfile('w2g4-')
    start(path,p,s,profile,'wave2','r1',m)
    report<-function()snapshot(path,p,s,profile,'wave2','r1',m)
    a<-report();check(a$recorded==0L&&a$declared==12L&&a$status=='RosterIncomplete')
    check(all(vapply(a$rows,function(r)r$recorded==0L&&r$pending==2L,logical(1))))
    z<-run(path,p,s,profile,'wave2','r1',1L,metadata=m)
    if(z$status[2]!='Recorded')stop('first slot not recorded')
    b<-report();r<-b$rows[[1]]
    check(r$recorded==1L&&r$pending==1L&&b$recorded==1L)
    if(i==1L)check(all(vapply(r$point,function(e)e$status %in% c('Withheld','EmptyEligibleCohort'),logical(1))))
    else if(i==5L)check(r$point$results[[1]]$status=='Withheld'&&r$point$results[[5]]$status=='CompletionBoundsAvailable'&&r$paired$status=='Withheld')
    else check(r$point$status=='Withheld')
    z<-run(path,p,s,profile,'wave2','r1',c(0L,2L),metadata=m)
    check(all(z$status[1:3]=='Recorded'))
    # Trace sampler with a hard failure while reporting: no hidden reruns.
    trace('sl_5b_draw_local',tracer=quote(stop('report unexpectedly samples')),where=asNamespace('SimLang'),print=FALSE)
    a<-tryCatch({x<-report();check(verify(x,path,p,s,profile,'wave2','r1',m));x},
        finally=untrace('sl_5b_draw_local',where=asNamespace('SimLang')))
    check(a$recorded==3L&&a$attempts==3L&&a$status=='RosterIncomplete'&&identical(a$operational_tip,z$tip))
    check(identical(a,report())&&identical(a$snapshot_id,hash(a$identity))&&!a$ideal_law_exactness&&!a$dispatch_authorized)
    check(identical(a$evidence_assurance,'structural_restore_not_independent_scientific_replay'))
    check(identical(a$ordered_compact_evidence[[1]],vapply(z$terminal[1:2],function(q)q$sha256,character(1))))
    check(a$rows[[1]]$recorded==2L&&a$rows[[2]]$recorded==1L&&a$rows[[3]]$recorded==0L)
    bad<-a;bad$rows[[1]]$recorded<-0L;err(verify(bad,path,p,s,profile,'wave2','r1',m))
    # Qualified independent in-call route, same exact source/slots; no use by production report.
    old<-if(i==1L)fn(oldruns[[i]])(p$native,s,profile,'wave2','r1',m,0:2)else fn(oldruns[[i]])(p$native,s,profile,'wave2','r1',0:2)
    for(sid in names(a$rows)){
        r<-a$rows[[sid]]
        if(i<=3L)check(identical(r$point,old$rows[[sid]]))
        else{
            check(identical(r$point,old$performance$rows[[sid]]))
            q<-if(i==4L)r$uncertainty else r$paired
            o<-old$rows[[sid]]
            check(identical(q,o[names(q)]))
        }
    }
    ref<-reference(i);r<-a$rows[[1]]
    if(i==1L){
        for(e in r$point){
            if(e$status!='Available')next
            ports<-lapply(z$terminal[[1]]$record$evidence$decisions,function(d)d$port)
            if(e$contract$operation %in% c('rejection_rate','size','power')){
                j<-which(vapply(ports,function(q)identical(q,e$contract$ports[[1]]),logical(1)))
                check(length(j)==1L&&close(e$value,mean(vapply(ref[1:2],function(v)as.double(abs(v$stat[j])>v$crit[j]),numeric(1)))))
            }
        }
    }else if(i==2L)check(close(r$point$value,mean(vapply(ref[1:2],function(v)(v$m-v$y)^2,numeric(1)))))
    else if(i==3L)check(close(r$point$value,mean(vapply(ref[1:2],function(v)v$covered,integer(1)))))
    else if(i==4L){
        v<-vapply(ref[1:2],function(v)(v$m-v$mu)^2,numeric(1));check(close(r$point$value,sqrt(mean(v))))
        check(close(r$uncertainty$mcse,sd(v)/(2*sqrt(2*mean(v)))))
    }else{
        good<-vapply(ref[1:2],function(v)v$sd>=2,logical(1));cover<-vapply(ref[1:2],function(v)v$covered,integer(1))
        check(r$point$terminal_failure==sum(!good)&&r$point$covered==sum(cover[good]))
        check(r$paired$jointly_available==sum(good))
        if(any(good))check(r$paired$value==0)else check(r$paired$status=='UndefinedEmptyCohort')
        check(close(r$point$results[[5]]$value$lower,sum(cover[good])/2))
    }
    check(identical(prior,seed())&&identical(kind,RNGkind()))
    unlink(path,recursive=TRUE)
    cat('W2G4 PROFILE:',programs[[i]],'3 recorded units; partial and complete scenario parity\n');flush.console()
}
# Nonexact reference produces missing contribution, never an available-case RMSE.
for(i in c(4L,5L)){
    s<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.study.siml')))
    txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
    s<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',sub('replicates = 2000','replicates = 2',txt,fixed=TRUE),fixed=TRUE)))
    p<-compile(s);path<-tempfile('w2g4-ref-');start(path,p,s,profile,'wave2','r1')
    z<-run(path,p,s,profile,'wave2','r1',2:3);check(all(z$status[3:4]=='Recorded'))
    a<-snapshot(path,p,s,profile,'wave2','r1');r<-a$rows[[2]]
    if(i==4L)check(r$point$recorded==2L&&r$point$available==0L&&r$point$status=='Withheld'&&is.null(r$uncertainty$mcse))
    else check(r$point$available==0L&&r$paired$status=='UndefinedEmptyCohort'&&r$point$valid_reference_unavailable+r$point$terminal_failure==2L)
    unlink(path,recursive=TRUE)
}
# Full prospective roster on empty ledger: no campaign, no false completeness.
s<-sl_read(file.path(root,'wave2','FuturePrediction.study.siml'));p<-compile(s);path<-tempfile('w2g4-full-')
start(path,p,s,profile,'wave2','r1');a<-snapshot(path,p,s,profile,'wave2','r1')
check(a$declared==12000L&&a$recorded==0L&&length(a$rows)==6L)
check(all(vapply(a$rows,function(r)r$declared==2000L&&r$point$status=='Withheld'&&is.null(r$point$denominator),logical(1))))
unlink(path,recursive=TRUE)
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2G4 SCOPED NATIVE PERSISTENT SCIENTIFIC REPORTING PASS; %d assertions; five profiles, nineteen recorded reduced units, qualified in-call parity, independent references, partial/full scenario cohorts, missing reference, no hidden sampling, 12000-unit prospective empty ledger; no production campaign\n',k))
