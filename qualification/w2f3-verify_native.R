args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
original<-sl_read(file.path(root,'wave2','FailureAware.study.siml'));txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s=src)fn('sl_w2f2_plan')(s,profile,'wave2','r1')
run<-function(p,slots,s=src)fn('sl_w2f2_execute')(p,s,profile,'wave2','r1',slots)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind();decode<-fn('sl_a4_unhex');hash<-fn('sl_w1e4_hash')
close<-function(x,y)isTRUE(all.equal(x,y,tolerance=2e-12,check.attributes=FALSE))
full<-make(original);check(full$identity$declared_units==12000L&&full$identity$config$capacity==12000L)
p<-make();check(p$identity$declared_units==12L&&p$identity$config$capacity==12L)
check(!p$aggregation_authorized&&!p$dispatch_authorized)
reference<-function(){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv)
    grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE);out<-vector('list',12L)
    for(i in seq_len(12L)){
        j<-(i-1L)%/%2L+1L;n<-grid$n[j];mu<-grid$mu[j]
        assign('.Random.seed',s,.GlobalEnv);u<-runif(2L*n)
        x<-mu+2*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
        s<-parallel::nextRNGStream(s);a<-mean(x);b<-sd(x);q<-qt(.975,n-1)
        out[[i]]<-list(x=x,mean=a,sd=b,q=q,ci=a+c(-1,1)*q*b/sqrt(n))
    };out
}
ref<-reference();check(identical(prior,seed())&&identical(kind,RNGkind()))
static<-fn('sl_w2f1_contracts')(src,profile,'wave2','r1')
hex<-fn('sl_a4_hex');val<-function(a)fn('sl_c4_items')(a$outcome)[[1L]]
grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE)
performance<-function(p,slots,s=src)fn('sl_w2f3_run')(p,s,profile,'wave2','r1',slots)
cat('W2F3 INDEPENDENT FAILURE POPULATION REFERENCES\n');flush.console()
r<-performance(p,11:0)
check(r$status=='RosterClassified'&&r$recorded==12L&&r$declared==12L&&!r$paired_authorized&&!r$dispatch_authorized)
check(identical(r$snapshot_id,hash(r$identity))&&identical(r$identity$slots,0:11))
for(i in seq_len(6L)){
    a<-r$rows[[i]];s<-static$scenarios[[i]];ix<-(2L*i-1L):(2L*i)
    success<-vapply(ref[ix],function(q)q$sd>=2,logical(1))
    covered<-vapply(ref[ix],function(q)q$ci[1]<=grid$mu[i]&&grid$mu[i]<=q$ci[2],logical(1))
    K<-sum(success&covered);A<-sum(success);F<-sum(!success);v<-a$results
    check(a$recorded==2L&&a$pending==0L&&a$valid_ports==A&&a$terminal_failure==F&&a$covered==K&&a$available==A)
    check(identical(a$states,ifelse(!success,'TerminalScientificFailure',ifelse(covered,'Covered','Uncovered'))))
    check(if(A==2L)v[[1]]$status=='Available'&&v[[1]]$value==K/2 else v[[1]]$status=='Withheld'&&is.null(v[[1]]$value))
    check(if(A>0L)v[[2]]$status=='Available'&&v[[2]]$denominator==A&&v[[2]]$value==K/A else v[[2]]$status=='UndefinedEmptyCohort'&&is.null(v[[2]]$value))
    check(v[[3]]$status=='Available'&&v[[3]]$value==K/2&&v[[4]]$status=='Available'&&v[[4]]$value==F/2)
    check(v[[5]]$value$lower==K/2&&v[[5]]$value$upper==(K+F)/2&&v[[5]]$unresolved==F)
    check(identical(lapply(v,function(q)q$contract),s$evaluations[1:5])&&a$paired$status=='PairedPending')
    # Independent gamma representation of the chi-square reference.
    check(close(a$model_reference$failure,pgamma((grid$n[i]-1)/2,shape=(grid$n[i]-1)/2))&&close(a$model_reference$success,pgamma((grid$n[i]-1)/2,shape=(grid$n[i]-1)/2,lower.tail=FALSE)))
    cat('W2F3 REDUCED SCENARIO:',grid$n[i],grid$mu[i],A,F,K,v[[5]]$value$lower,v[[5]]$value$upper,'\n')
}
check(sum(vapply(r$rows,function(a)a$terminal_failure,integer(1)))==7L)
cat('W2F3 INCOMPLETE AND REFERENCE CONTROLS\n');flush.console()
z<-performance(p,c(2L,0L,1L))
check(z$status=='RosterIncomplete'&&z$recorded==3L&&z$rows[[1]]$recorded==2L&&z$rows[[2]]$pending==1L)
check(z$rows[[2]]$results[[2]]$status=='Withheld'&&z$rows[[2]]$results[[4]]$status=='Withheld')
check(z$rows[[3]]$results[[5]]$value$lower==0&&z$rows[[3]]$results[[5]]$value$upper==1)
check(identical(z,performance(p,0:2)))
check(fn('sl_w2f3_check')(z,p,src,profile,'wave2','r1',0:2))
orig<-performance(full,11999L,original)
check(orig$declared==12000L&&orig$recorded==1L&&orig$status=='RosterIncomplete')
check(all(vapply(orig$rows,function(a)a$declared==2000L&&a$results[[4]]$status=='Withheld',logical(1))))
bad<-z;bad$rows[[1]]$results[[4]]$value<-0;bad$identity$rows_sha256<-hash(bad$rows);bad$snapshot_id<-hash(bad$identity);err(fn('sl_w2f3_check')(bad,p,src,profile,'wave2','r1',0:2))
err(performance(p,c(0L,0L)));err(performance(p,12L))
operand<-fn('sl_w2f3_operand_local')
q<-r$receipts[[1]];q$receipt$memberships$restricted$membership<-1L;q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
q<-r$receipts[[1]];q$receipt$restricted$guard$status<-'Valid';q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
q<-r$receipts[[1]];q$receipt$regular<-r$receipts[[2]]$receipt$regular;q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
q<-r$receipts[[1]];q$receipt$reference<-r$receipts[[3]]$receipt$reference;q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
nonexact<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
np<-make(nonexact);nr<-performance(np,2:3,nonexact);a<-nr$rows[[2]]
check(a$recorded==2L&&a$available==0L&&a$valid_reference_unavailable==a$valid_ports)
check(a$results[[4]]$status=='Available'&&a$results[[4]]$value==a$terminal_failure/2)
check(a$results[[2]]$status=='UndefinedEmptyCohort'&&a$results[[5]]$value$lower==0&&a$results[[5]]$value$upper==1)
check(if(a$terminal_failure==2L)a$results[[3]]$value==0 else a$results[[3]]$status=='Withheld')
cat('W2F3 EXHAUSTIVE FIXED COHORT AND COMPLETION REFERENCES\n');flush.console()
reduce<-fn('sl_w2f3_reduce_local')
labels<-c('Pending','Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
cases<-expand.grid(rep(list(labels),3),stringsAsFactors=FALSE)
for(i in seq_len(nrow(cases))){
    x<-as.character(unlist(cases[i,],use.names=FALSE));a<-reduce(x,3L);v<-a$results
    # Independent enumeration of binary hypothetical completions.
    mem<-ifelse(x=='Covered',1L,ifelse(x=='Uncovered',0L,NA_integer_))
    candidates<-expand.grid(rep(list(0:1),3));keep<-rep(TRUE,nrow(candidates))
    for(j in which(!is.na(mem)))keep<-keep&candidates[[j]]==mem[j]
    rates<-rowMeans(candidates[keep,,drop=FALSE])
    check(v[[5]]$value$lower==min(rates)&&v[[5]]$value$upper==max(rates))
    classified<-!any(x %in% c('Pending','Unresolved'))
    known<-!is.na(mem);A<-sum(known)
    check(if(all(known))v[[1]]$value==mean(mem) else is.null(v[[1]]$value))
    check(if(!classified)v[[2]]$status=='Withheld' else if(A==0)v[[2]]$status=='UndefinedEmptyCohort' else v[[2]]$value==mean(mem[known]))
    joint<-mem;joint[x=='TerminalScientificFailure']<-0L
    check(if(anyNA(joint))is.null(v[[3]]$value) else v[[3]]$value==mean(joint))
    check(if(classified)v[[4]]$value==mean(x=='TerminalScientificFailure') else is.null(v[[4]]$value))
}
err(reduce(c('Covered','Bogus'),2L));err(reduce(c('Covered',NA_character_),2L));err(reduce('Covered',2L))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2F3 SCOPED NATIVE FAILURE-AWARE PERFORMANCE PASS; %d assertions; twelve actual reduced units, six independent scenario references, 216 exhaustive fixed cohort cases and binary completion enumeration, reference and replay controls; no paired reduction or full campaign\n',k))
