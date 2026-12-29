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
# W2H final integration: independently reproduce Normal samples and every
# scenario-level scientific evaluation on a separately declared reduced roster.
start<-fn('sl_w2g3_start');run<-fn('sl_w2g3_run');snapshot<-fn('sl_w2g4_snapshot')
verify<-fn('sl_w2g4_check');restore<-fn('sl_w2g3_restore');audit<-fn('sl_w2g3_audit')
reference<-function(i){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    draw<-function(n,mu,sigma){
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        state<<-parallel::nextRNGStream(state)
        mu+sigma*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
    }
    design<-if(i==1L)expand.grid(mu=c(0,.2,.5),n=c(20L,100L))else expand.grid(mu=c(0,1),n=c(20L,50L,100L))
    lapply(seq_len(12L),function(j){
        d<-design[(j-1L)%/%2L+1L,];n<-d$n;mu<-d$mu
        x<-draw(n,mu,if(i==1L)1 else 2);y<-if(i==2L)draw(1L,mu,2)else NULL
        m<-mean(x);sd0<-sd(x);crit<-qt(.975,n-1L);ci<-m+c(-1,1)*crit*sd0/sqrt(n)
        list(n=n,mu=mu,m=m,sd=sd0,y=y,ci=ci,covered=as.integer(ci[1]<=mu&&mu<=ci[2]),
             decision=c(abs(sqrt(n)*m/sd0)>crit,abs(sqrt(n)*m)>qnorm(.975)))
    })
}
cat('W2H SOURCE AUTHORITY AND COMPLETE PROSPECTIVE ROSTERS\n');flush.console()
check(nrow(reg)==15L&&all(reg$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3'))
for(j in seq_len(nrow(reg)))check(identical(sha(sl_read(file.path(root,reg$path[j]))),reg$sha256[j]))
total<-streams<-0L;srcs<-vector('list',5L)
for(i in seq_along(programs)){
    s<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.study.siml')))
    e<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.execute.siml')))
    r<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.report.siml')))
    ast<-sl_parse_source(c(s,charToRaw('\n'),e,charToRaw('\n'),r))
    tags<-vapply(ast$tree$declarations,function(d)d$tag,character(1))
    check(identical(tail(tags,2L),c('execute_declaration','report_declaration'))&&sum(tags=='study_declaration')==1L)
    m<-if(i==1L)metadata(s)else NULL;p<-compile(s,m);h<-p$identity
    check(h$declared_units==12000L&&h$declared_streams==if(i==2L)24000L else 12000L)
    check(length(h$scenario_order)==6L&&h$replication$replicates==2000L&&!p$dispatch_authorized&&!p$scientific_admission)
    check(identical(h$source_sha256,sha(s))&&identical(h$capability,caps[[i]]))
    err(compile(c(s,charToRaw('\n'),e),m))
    t<-project(p,11999L);check(t$identity$selector$replicate==2000L&&t$identity$streams[[1]]$record$slot==if(i==2L)23998L else 11999L)
    total<-total+h$declared_units;streams<-streams+h$declared_streams;srcs[[i]]<-s
}
check(total==60000L&&streams==72000L)
cat('W2H PROSPECTIVE:',total,'units;',streams,'streams; execute/report parse only\n');flush.console()
cat('W2H COMPLETE REDUCED FIVE-PROFILE INTEGRATION\n');flush.console()
nref<-0L;recorded<-0L
for(i in seq_along(programs)){
    txt<-rawToChar(srcs[[i]]);Encoding(txt)<-'UTF-8'
    s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
    m<-if(i==1L)metadata(s)else NULL;p<-compile(s,m);path<-tempfile('w2h-')
    invisible(start(path,p,s,profile,'wave2','r1',m))
    z<-run(path,p,s,profile,'wave2','r1',5:0,metadata=m)
    check(all(z$status[1:6]=='Recorded')&&all(z$status[7:12]=='Pending'))
    mid<-snapshot(path,p,s,profile,'wave2','r1',m)
    check(mid$recorded==6L&&mid$status=='RosterIncomplete')
    z<-run(path,p,s,profile,'wave2','r1',6:11,metadata=m)
    check(all(z$status=='Recorded')&&all(z$attempts==1L)&&z$sequence==24L)
    out<-snapshot(path,p,s,profile,'wave2','r1',m)
    check(out$status=='RosterRecorded'&&out$recorded==12L&&out$declared==12L&&out$attempts==12L)
    check(identical(mid$rows[1:3],out$rows[1:3]))
    check(identical(out$identity$rows_sha256,hash(out$rows))&&identical(out$identity$ordered_compact_evidence_sha256,hash(out$ordered_compact_evidence))&&identical(out$snapshot_id,hash(out$identity)))
    check(!out$dispatch_authorized&&!out$ideal_law_exactness)
    check(verify(out,path,p,s,profile,'wave2','r1',m))
    check(audit(path,p,s,profile,'wave2','r1',c(0L,11L),m))
    ref<-reference(i)
    for(j in seq_along(out$rows)){
        row<-out$rows[[j]];ix<-(2L*j-1L):(2L*j);rr<-ref[ix]
        check(row$recorded==2L&&row$pending==0L&&row$declared==2L)
        check(identical(out$ordered_compact_evidence[[j]],vapply(z$terminal[ix],function(q)q$sha256,character(1))))
        if(i==1L){
            d<-do.call(rbind,lapply(rr,function(v)as.integer(v$decision)))
            check(identical(vapply(z$terminal[ix],function(q)q$record$evidence$hypothesis_truth,logical(1)),rep(rr[[1]]$mu==0,2)))
            for(k in seq_along(ix)){
                a<-z$terminal[[ix[k]]]$record$evidence$decisions
                check(identical(vapply(a,function(v)v$decision,logical(1)),as.logical(d[k,])))
            }
            for(e in row$point){
                op<-e$contract$operation
                eligible<-if(op=='size')rr[[1]]$mu==0 else if(op=='power')rr[[1]]$mu!=0 else TRUE
                if(!eligible)check(e$status=='EmptyEligibleCohort'&&e$declared_eligible==0L&&is.null(e$value))
                else{
                    v<-switch(op,rejection_rate={ports<-lapply(z$terminal[[ix[1]]]$record$evidence$decisions,function(x)x$port);k<-which(vapply(ports,function(x)identical(x,e$contract$ports[[1]]),logical(1)));mean(d[,k])},size=mean(d[,1]),power=mean(d[,1]),paired_difference=mean(d[,1]-d[,2]))
                    check(e$status=='Available'&&e$denominator==2L&&close(e$value,v))
                }
                nref<-nref+1L
            }
        }else if(i==2L){
            v<-vapply(rr,function(x)(x$m-x$y)^2,numeric(1))
            check(row$point$status=='Available'&&row$point$denominator==2L&&close(row$point$value,mean(v)))
            check(close(row$point$model_reference$value,4+4/rr[[1]]$n));nref<-nref+1L
        }else if(i==3L){
            v<-vapply(rr,function(x)x$covered,integer(1))
            check(row$point$status=='Available'&&row$point$denominator==2L&&close(row$point$value,mean(v)));nref<-nref+1L
        }else if(i==4L){
            v<-vapply(rr,function(x)(x$m-x$mu)^2,numeric(1))
            check(row$point$status=='Available'&&row$point$denominator==2L&&close(row$point$value,sqrt(mean(v))))
            check(row$uncertainty$status=='ModelBasedMCSEAvailable'&&close(row$uncertainty$mcse,sd(v)/(2*sqrt(2*mean(v)))))
            nref<-nref+2L
        }else{
            good<-vapply(rr,function(x)x$sd>=2,logical(1));c0<-vapply(rr,function(x)x$covered,integer(1))
            K<-sum(c0[good]);A<-sum(good);F<-2L-A;res<-row$point$results
            check(row$point$terminal_failure==F&&row$point$available==A&&row$point$covered==K)
            if(A==2L)check(res[[1]]$status=='Available'&&close(res[[1]]$value,K/2))else check(res[[1]]$status=='Withheld'&&is.null(res[[1]]$denominator))
            if(A>0L)check(res[[2]]$status=='Available'&&close(res[[2]]$value,K/A))else check(res[[2]]$status=='UndefinedEmptyCohort')
            check(res[[3]]$status=='Available'&&close(res[[3]]$value,K/2))
            check(res[[4]]$status=='Available'&&close(res[[4]]$value,F/2))
            check(close(res[[5]]$value$lower,K/2)&&close(res[[5]]$value$upper,(K+F)/2))
            check(row$paired$jointly_available==A)
            if(A>0L)check(row$paired$status=='Available'&&row$paired$denominator==A&&row$paired$value==0)else check(row$paired$status=='UndefinedEmptyCohort')
            nref<-nref+6L
        }
    }
    err(run(path,p,s,profile,'wave2','r1',0L,metadata=m))
    check(identical(prior,seed())&&identical(kind,RNGkind()))
    recorded<-recorded+out$recorded
    cat('W2H PROFILE:',programs[[i]],'12 recorded units; six scenario references; full reduced roster\n');flush.console()
    unlink(path,recursive=TRUE)
}
check(recorded==60L&&nref==90L)
# Changed shared ledger implementation must preserve the qualified W1 route.
cat('W2H INHERITED W1G3 REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w1g3-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2H SCOPED NATIVE WAVE 2 INTEGRATION PASS; %d assertions; 60 actual reduced units, 30 scenarios, 90 evaluation references; 60000 prospective units and 72000 streams, fifteen source blocks, inherited W1G3 regression; no production campaign or general public dispatch\n',k))
