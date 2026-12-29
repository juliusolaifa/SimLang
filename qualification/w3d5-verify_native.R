args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','RegressionComparison.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='RegressionComparison'&sr$kind=='study']))
original<-s;txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s)fn('sl_w3d5_plan')(s,profile,'wave3','r1')
run<-function(p,slots,s0=s)fn('sl_w3d5_run')(p,s0,profile,'wave3','r1',slots)
verify<-function(q,p,slots,s0=s)fn('sl_w3d5_check')(q,p,s0,profile,'wave3','r1',slots)
hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=3e-12,check.attributes=FALSE))
p<-make(s);full<-make(original)
check(full$identity$declared_units==24000L&&full$identity$declared_streams==48000L&&full$generation$identity$config$capacity==48000L&&!full$generation$registered_state_realized)
check(p$identity$declared_units==24L&&p$identity$declared_streams==48L&&p$generation$identity$config$capacity==48L&&p$generation$identity$shared_observations)
last<-fn('sl_fixed_two_component_task_local')(full$generation,23999L)
check(last$identity$unit$replicate==2000L&&identical(vapply(last$identity$streams,function(a)a$record$slot,integer(1)),c(47998L,47999L)))
grid<-expand.grid(law=c('Normal','StudentT3'),beta=c(0,.5,1),n=c(50L,100L),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
reference<-function(){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    draw<-function(n){
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        state<<-parallel::nextRNGStream(state)
        sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos(2*pi*u[seq.int(2L,2L*n,2L)])
    }
    lapply(seq_len(24L),function(k){
        i<-(k-1L)%/%2L+1L
        n<-grid$n[i];x<-draw(n)
        if(grid$law[i]=='Normal')e<-draw(n) else{
            z<-matrix(draw(4L*n),nrow=n,ncol=4L,byrow=TRUE)
            e<-z[,1L]/sqrt(rowSums(z[,2:4,drop=FALSE]^2)/3)
        }
        list(x=x,e=e,y=grid$beta[i]*x+e)
    })
}
ref<-reference();check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3D5 REGISTERED PAIRED REGRESSION REFERENCES\n');flush.console()
static<-fn('sl_w3d1_contracts')(s,profile,'wave3','r1')
a<-run(p,23:0)
check(a$status=='RosterRecorded'&&a$declared==24L&&a$recorded==24L&&!a$scientific_mcse_authorized&&!a$dispatch_authorized)
check(identical(a$identity$slots,0:23)&&identical(a$snapshot_id,hash(a$identity)))
check(identical(p$identity$adapter_registry_id,p$registry$registry_id))
L<-matrix(NA_real_,24,2);states<-character(24)
for(i in seq_len(24L)){
    q<-a$receipts[[i]];r<-q$receipt;g<-r$generation$receipt;m<-r$method$record;op<-a$operands[[i]];v<-ref[[i]]
    j<-(i-1L)%/%2L+1L;n<-grid$n[j];b<-grid$beta[j]
    check(identical(q$receipt_sha256,hash(r))&&identical(r$generation$receipt_sha256,hash(g))&&r$status=='RecordedMethodOutcomes')
    check(identical(r$method$sha256,hash(m))&&identical(r$contribution_sha256,hash(r$contribution))&&identical(r$custody$registry_id,p$registry$registry_id))
    check(close(fn('sl_w3c2_decode')(g$design,list(n)),v$x)&&close(fn('sl_w3c2_decode')(g$error,list(n)),v$e)&&close(fn('sl_w3c2_decode')(g$response,list(n)),v$y))
    x<-fn('sl_w3c2_decode')(g$design,list(n));y<-fn('sl_w3c2_decode')(g$response,list(n))
    check(identical(m$observation$x_bits,as.list(vapply(g$design$payload$items,function(a)a$bits,character(1),USE.NAMES=FALSE)))&&
        identical(m$observation$y_bits,as.list(vapply(g$response$payload$items,function(a)a$bits,character(1),USE.NAMES=FALSE))))
    check(identical(r$unit,m$unit)&&identical(r$unit,op$unit)&&identical(r$custody$observation_sha256,m$observation_sha256))
    check(g$design$start$record$slot==2L*(i-1L)&&g$error$start$record$slot==2L*(i-1L)+1L)
    d<-data.frame(x=x,y=y)
    f<-stats::lm(y~x,data=d)
    warn<-character();rob<-withCallingHandlers(MASS::rlm(y~x,data=d),warning=function(w){warn<<-c(warn,conditionMessage(w));invokeRestart('muffleWarning')})
    ols<-sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
    left<-m$methods[[1L]]$fit;right<-m$methods[[2L]]$fit
    check(left$status=='Available'&&close(decode(left$estimate_bits),ols)&&close(decode(left$estimate_bits),unname(coef(f)['x'])))
    L[i,1]<-(coef(f)[['x']]-b)^2
    states[i]<-if(!isTRUE(rob$converged))'TerminalScientificFailure'else if(length(warn)||!is.finite(rob$s)||rob$s<=0)'Unresolved'else'Available'
    check(identical(right$status,states[i])&&identical(op$failure_state,states[i]))
    if(states[i]=='Available'){
        check(close(decode(right$estimate_bits),unname(coef(rob)['x']))&&close(decode(right$diagnostics$scale_bits),rob$s))
        L[i,2]<-(coef(rob)[['x']]-b)^2;check(close(decode(op$right_bits),L[i,2]))
    }else check(is.null(op$right_bits)&&is.null(right$estimate_bits))
    check(close(decode(op$left_bits),L[i,1])&&decode(r$contribution$reference$bits)==b)
    check(all(vapply(m$methods,function(z)identical(z$observation_sha256,m$observation_sha256)&&z$access$status=='authorized'&&!z$access$oracle,logical(1))))
    check(identical(op$target,static$scenarios[[j]]$truth$identity)&&!r$scientific_admission)
}
for(j in seq_len(12L)){
    row<-a$rows[[j]];ix<-(2L*j-1L):(2L*j);res<-row$results
    check(row$recorded==2L&&row$declared==2L&&close(res[[1L]]$value,sqrt(mean(L[ix,1]))))
    if(all(states[ix]=='Available')){
        check(res[[2L]]$status=='Available'&&close(res[[2L]]$value,sqrt(mean(L[ix,2]))))
        check(res[[3L]]$status=='Available'&&close(res[[3L]]$value,sqrt(mean(L[ix,1]))-sqrt(mean(L[ix,2]))))
        if(all(colMeans(L[ix,,drop=FALSE])>0)){
            g<-c(1,-1)/(2*sqrt(colMeans(L[ix,,drop=FALSE])))
            v<-sd(as.vector(L[ix,,drop=FALSE]%*%g))/sqrt(2)
            check(res[[4L]]$numerical_preview$status=='NumericalPreviewAvailable'&&close(res[[4L]]$numerical_preview$value,v))
        }
    }else check(res[[2L]]$status=='Withheld'&&res[[3L]]$status=='Withheld')
    check(res[[4L]]$status=='Withheld'&&is.null(res[[4L]]$value)&&!row$scientific_mcse_authorized)
    if(any(states[ix]=='Unresolved'))check(res[[5L]]$status=='Withheld')
    else check(res[[5L]]$status=='Available'&&res[[5L]]$value==mean(states[ix]=='TerminalScientificFailure'))
    cat('W3D5 SCENARIO:',j,'law',grid$law[j],'n',grid$n[j],'slope',grid$beta[j],'robust states',paste(states[ix],collapse=','),'paired',row$paired_available,'scientific MCSE withheld\n')
}
cat('W3D5 OBSERVATION, COHORT AND REPLAY CONTROLS\n');flush.console()
z<-run(p,c(2L,0L,1L))
check(z$status=='RosterIncomplete'&&z$recorded==3L&&z$rows[[2L]]$results[[3L]]$status=='Withheld'&&z$rows[[2L]]$results[[5L]]$status=='Withheld')
check(identical(z$receipts,a$receipts[1:3])&&identical(z$operands,a$operands[1:3]))
check(verify(z,p,0:2));bad<-z;bad$rows[[1L]]$results[[4L]]$value<-0;err(verify(bad,p,0:2))
op<-fn('sl_w3d5_operand_local')
q<-a$receipts[[1L]];q$receipt$method<-a$receipts[[2L]]$receipt$method;q$receipt_sha256<-hash(q$receipt);err(op(q,p,static))
q<-a$receipts[[1L]];q$receipt$generation$receipt$error$cursor$used<-0L;q$receipt$generation$receipt_sha256<-hash(q$receipt$generation$receipt);q$receipt_sha256<-hash(q$receipt);err(op(q,p,static))
q<-a$receipts[[1L]];q$receipt$contribution$contributions[[1L]]$squared_error_bits<-hex(99);q$receipt$contribution_sha256<-hash(q$receipt$contribution);q$receipt_sha256<-hash(q$receipt);err(op(q,p,static))
bad<-p;bad$registry$identity$entries[[2L]]$version<-'wrong';bad$registry$registry_id<-hash(bad$registry$identity);err(run(bad,0L))
err(run(p,c(0L,0L)));err(run(p,24L));err(run(p,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3D5 SCOPED NATIVE REGISTERED REGRESSION PASS; %d assertions; 24 actual reduced units, 48 registered streams, 48 primary external fits, twelve independent scenario references, %d robust available, %d terminal failures, %d unresolved; scientific MCSE withheld; no full campaign or durable ledger\n',k,sum(states=='Available'),sum(states=='TerminalScientificFailure'),sum(states=='Unresolved')))
