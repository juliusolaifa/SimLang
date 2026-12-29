args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
hash<-fn('sl_w1e4_hash');sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
programs<-c('QuadraticOptimization','SupportRecovery','RegressionComparison')
caps<-c('quadratic','support_recovery','regression_comparison')
native_names<-c('sl_w3b3_plan','sl_w3c2_plan','sl_w3d5_plan')
scenarios<-c(6L,4L,12L);units<-c(12000L,8000L,24000L);multiplicity<-c(1L,2L,2L)
reg<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
compile<-function(s)fn('sl_w3e1_compile')(s,profile,'wave3','r1')
select<-function(p,s,slots)fn('sl_w3e1_select')(p,s,profile,'wave3','r1',slots)
project<-fn('sl_w3e1_task_local')
start<-fn('sl_w3e3_start');restore<-fn('sl_w3e3_restore');run<-fn('sl_w3e3_run');recover<-fn('sl_w3e3_recover')
append<-fn('sl_w3e3_append_local');audit<-fn('sl_w3e3_audit');validate<-fn('sl_w3e3_validate_local')
ctx<-fn('sl_w3e2_context_local');execute<-fn('sl_w3e2_execute');hex<-fn('sl_a4_hex')
snapshot<-fn('sl_w3e4_snapshot');report<-fn('sl_w3e4_table')
stores<-c('results/07-optimization','results/04-highdim','results/02-regression')
native_run<-c('sl_w3b3_run','sl_w3c4_run','sl_w3d5_run')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-11,check.attributes=FALSE))
decode<-fn('sl_w2g2_bits_local')
# Independent references: base R stream progression and numerical procedures.
# No candidate-generated observations are used as reference inputs.
reference<-function(i){
    prior<-seed();kind<-RNGkind()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    draw<-function(n){
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        state<<-parallel::nextRNGStream(state)
        sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos(2*pi*u[seq.int(2L,2L*n,2L)])
    }
    grid<-switch(as.character(i),
        '1'=expand.grid(mu=c(0,1),n=c(20L,50L,100L),KEEP.OUT.ATTRS=FALSE),
        '2'=expand.grid(p=c(20L,100L),n=c(50L,100L),KEEP.OUT.ATTRS=FALSE),
        '3'=expand.grid(law=c('Normal','StudentT3'),beta=c(0,.5,1),n=c(50L,100L),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE))
    lapply(seq_len(2L*nrow(grid)),function(k0){
        d<-grid[(k0-1L)%/%2L+1L,];n<-d$n
        if(i==1L){
            x<-d$mu+2*draw(n);a<-mean(x)
            return(list(estimate=a,truth=d$mu,loss=(a-d$mu)^2,n=n))
        }
        if(i==2L){
            X<-matrix(draw(n*d$p),nrow=n,ncol=d$p,byrow=TRUE)
            y<-as.vector(X%*%c(1,-1,rep(0,d$p-2L)))+draw(n)
            score<-abs(as.vector(crossprod(X,y)));sel<-sort(order(-score,seq_along(score))[1:2])
            return(list(indices=as.integer(sel),loss=as.integer(length(setdiff(sel,1:2))+length(setdiff(1:2,sel))),n=n,p=d$p))
        }
        x<-draw(n)
        if(d$law=='Normal')e<-draw(n)else{
            z<-matrix(draw(4L*n),nrow=n,ncol=4L,byrow=TRUE)
            e<-z[,1L]/sqrt(rowSums(z[,2:4,drop=FALSE]^2)/3)
        }
        y<-d$beta*x+e;dat<-data.frame(x=x,y=y)
        ols<-sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
        warn<-character();rob<-withCallingHandlers(MASS::rlm(y~x,data=dat),
            warning=function(w){warn<<-c(warn,conditionMessage(w));invokeRestart('muffleWarning')})
        st<-if(!isTRUE(rob$converged))'TerminalScientificFailure'else if(length(warn)||!is.finite(rob$s)||rob$s<=0)'Unresolved'else'Available'
        r<-if(st=='Available')unname(coef(rob)['x'])else NA_real_
        list(left=ols,right=r,truth=d$beta,loss=c((ols-d$beta)^2,(r-d$beta)^2),state=st,n=n,law=d$law)
    })
}
cat('W3F SOURCE AUTHORITY AND PROSPECTIVE ROSTERS\n');flush.console()
check(nrow(reg)==9L&&all(reg$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3'))
for(j in seq_len(nrow(reg)))check(identical(sha(sl_read(file.path(root,reg$path[j]))),reg$sha256[j]))
srcs<-vector('list',3L);total<-streams<-0L
for(i in 1:3){
    getsrc<-function(kind0)sl_read(file.path(root,'wave3',paste0(programs[i],'.',kind0,'.siml')))
    s<-getsrc('study');ex<-getsrc('execute');rs<-getsrc('report')
    ast<-sl_parse_source(c(s,charToRaw('\n'),ex,charToRaw('\n'),rs))
    tags<-vapply(ast$tree$declarations,function(d)d$tag,character(1))
    check(identical(tail(tags,2L),c('execute_declaration','report_declaration'))&&sum(tags=='study_declaration')==1L)
    p<-compile(s);h<-p$identity
    check(h$declared_units==units[i]&&h$declared_streams==units[i]*multiplicity[i]&&length(h$scenario_order)==scenarios[i])
    check(h$replication$replicates==2000L&&identical(h$source_sha256,sha(s))&&h$capability==caps[i]&&!p$dispatch_authorized)
    request<-fn('sl_w3e4_request')(ex,rs,s,profile,p,stores[i],'snapshot-001')
    check(identical(request$keys,h$evaluations)&&identical(request$report_sha256,sha(rs)))
    t<-project(p,h$declared_units-1L);check(t$identity$selector$replicate==2000L&&tail(t$identity$streams,1)[[1]]$record$slot==h$declared_streams-1L)
    total<-total+h$declared_units;streams<-streams+h$declared_streams;srcs[[i]]<-list(study=s,execute=ex,report=rs)
}
check(total==44000L&&streams==76000L)
cat('W3F PROSPECTIVE:',total,'units;',streams,'streams; nine original source blocks\n')
cat('W3F COMPLETE REDUCED INTEGRATION\n');flush.console()
recorded<-nref<-nsc<-nstreams<-robust_available<-robust_failure<-robust_unresolved<-0L
for(i in 1:3){
    txt<-rawToChar(srcs[[i]]$study);Encoding(txt)<-'UTF-8'
    s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
    p<-compile(s);h<-p$identity;N<-h$declared_units;path<-tempfile('w3f-')
    check(N==2L*scenarios[i]&&h$declared_streams==N*multiplicity[i])
    invisible(start(path,p,s,profile,'wave3','r1'))
    # First scenario in reverse order, then restore and finish all remaining.
    z<-run(path,p,s,profile,'wave3','r1',1:0)
    check(all(z$status[1:2]=='Recorded')&&all(z$status[-(1:2)]=='Pending'))
    mid<-snapshot(path,p,s,profile,'wave3','r1')
    check(mid$recorded==2L&&mid$status=='RosterIncomplete')
    z<-run(path,p,s,profile,'wave3','r1',seq.int(2L,N-1L))
    check(all(z$status=='Recorded')&&all(z$attempts==1L)&&z$sequence==2L*N)
    out<-snapshot(path,p,s,profile,'wave3','r1')
    check(out$status=='RosterRecorded'&&out$recorded==N&&out$declared==N&&out$attempts==N)
    check(identical(mid$rows[[1]],out$rows[[1]])&&identical(out$operational_tip,z$tip))
    check(identical(out$identity$rows_sha256,hash(out$rows))&&identical(out$identity$ordered_compact_evidence_sha256,hash(out$ordered_compact_evidence))&&identical(out$snapshot_id,hash(out$identity)))
    check(!out$dispatch_authorized&&!out$ideal_law_exactness&&!out$scientific_mcse_authorized)
    tbl<-report(path,p,s,profile,'wave3','r1',srcs[[i]]$execute,srcs[[i]]$report,stores[i],'snapshot-001')
    check(tbl$roster_status=='RosterRecorded'&&identical(tbl$identity$snapshot_id,out$snapshot_id)&&identical(tbl$table_id,hash(tbl$identity)))
    check(identical(tbl$identity$rows_sha256,hash(tbl$rows)))
    ref<-reference(i);check(length(ref)==N&&identical(before,seed())&&identical(kind,RNGkind()))
    for(j in seq_along(out$rows)){
        row<-out$rows[[j]];a<-row$performance;ix<-(2L*j-1L):(2L*j);rr<-ref[ix]
        check(row$recorded==2L&&row$pending==0L&&row$declared==2L&&all(row$ledger_states=='Recorded'))
        check(identical(out$ordered_compact_evidence[[j]],vapply(z$terminal[ix],function(q)q$sha256,character(1))))
        for(l in 1:2){
            q<-z$terminal[[ix[l]]];e<-q$record$evidence;v<-rr[[l]]
            check(identical(q$sha256,hash(q$record))&&q$record$slot==ix[l]-1L&&q$record$unit$replicate==l)
            check(length(q$record$streams)==multiplicity[i]&&all(vapply(q$record$streams,function(st)st$status=='Available',logical(1))))
            if(i==1L){
                check(e$status=='Available'&&close(decode(e$estimate_bits),v$estimate)&&decode(e$truth_bits)==v$truth)
                check(close(decode(e$squared_error_bits),v$loss)&&e$minimizer$cardinality==1L)
            }else if(i==2L){
                check(e$status=='Available'&&identical(unlist(e$estimate_indices,use.names=FALSE),v$indices)&&identical(e$loss,v$loss))
            }else{
                check(identical(e$failure_state,v$state)&&decode(e$truth_bits)==v$truth)
                check(close(decode(e$methods[[1]]$estimate_bits),v$left)&&close(decode(e$left_bits),v$loss[1]))
                if(v$state=='Available')check(close(decode(e$methods[[2]]$estimate_bits),v$right)&&close(decode(e$right_bits),v$loss[2]))
                else check(is.null(e$right_bits)&&is.null(e$methods[[2]]$estimate_bits))
                robust_available<-robust_available+as.integer(v$state=='Available')
                robust_failure<-robust_failure+as.integer(v$state=='TerminalScientificFailure')
                robust_unresolved<-robust_unresolved+as.integer(v$state=='Unresolved')
            }
        }
        if(i==1L){
            L<-vapply(rr,function(v)v$loss,numeric(1))
            check(a$status=='Available'&&a$denominator==2L&&close(a$value,sqrt(mean(L)))&&close(a$model_reference$value,2/sqrt(rr[[1]]$n)))
            nref<-nref+1L
        }else if(i==2L){
            L<-vapply(rr,function(v)v$loss,integer(1))
            check(a$status=='Available'&&a$denominator==2L&&close(a$value,mean(L))&&is.null(a$mcse))
            nref<-nref+1L
        }else{
            L<-do.call(rbind,lapply(rr,function(v)v$loss));st<-vapply(rr,function(v)v$state,character(1));res<-a$results
            check(res[[1]]$status=='Available'&&close(res[[1]]$value,sqrt(mean(L[,1]))))
            if(all(st=='Available')){
                check(res[[2]]$status=='Available'&&close(res[[2]]$value,sqrt(mean(L[,2]))))
                check(res[[3]]$status=='Available'&&close(res[[3]]$value,sqrt(mean(L[,1]))-sqrt(mean(L[,2]))))
                if(all(colMeans(L)>0)){
                    g<-c(1,-1)/(2*sqrt(colMeans(L)));v<-sd(as.vector(L%*%g))/sqrt(2)
                    check(res[[4]]$numerical_preview$status=='NumericalPreviewAvailable'&&close(res[[4]]$numerical_preview$value,v))
                }
            }else check(res[[2]]$status=='Withheld'&&res[[3]]$status=='Withheld')
            check(res[[4]]$status=='Withheld'&&is.null(res[[4]]$value)&&!a$scientific_mcse_authorized)
            if(any(st=='Unresolved'))check(res[[5]]$status=='Withheld')else check(res[[5]]$status=='Available'&&res[[5]]$value==mean(st=='TerminalScientificFailure'))
            nref<-nref+5L
        }
        res<-if(i==3L)a$results else list(a)
        for(l in seq_along(res)){
            c0<-tbl$rows[[j]]$cells[[l]];r<-res[[l]]
            check(identical(c0$status,r$status)&&identical(c0$value,r$value)&&identical(c0$reason,r$reason)&&identical(c0$denominator,r$denominator))
        }
    }
    check(fn('sl_w3e4_check')(out,path,p,s,profile,'wave3','r1'))
    check(audit(path,p,s,profile,'wave3','r1',0L))
    err(run(path,p,s,profile,'wave3','r1',0L))
    check(identical(z,restore(path,p,s,profile,'wave3','r1'))&&identical(before,seed())&&identical(kind,RNGkind()))
    recorded<-recorded+N;nstreams<-nstreams+h$declared_streams;nsc<-nsc+length(out$rows)
    cat('W3F PROFILE:',programs[i],N,'recorded units;',length(out$rows),'scenario references;',h$declared_streams,'streams; complete reduced roster\n');flush.console()
    unlink(path,recursive=TRUE)
}
check(recorded==44L&&nstreams==76L&&nsc==22L&&nref==70L)
check(robust_available+robust_failure+robust_unresolved==24L)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3F SCOPED NATIVE WAVE 3 INTEGRATION PASS; %d assertions; 44 actual reduced units, 22 scenarios, 76 streams, 70 evaluation/disposition references, 48 primary regression fits; robust available %d terminal failures %d unresolved %d; 44000 prospective units and 76000 streams, nine source blocks; scientific MCSE withheld; no full campaign or general dispatch\n',k,robust_available,robust_failure,robust_unresolved))
