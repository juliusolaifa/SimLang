args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','SupportRecovery.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='SupportRecovery'&sr$kind=='study']))
original<-s;txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s)fn('sl_w3c2_plan')(s,profile,'wave3','r1')
run<-function(p,slots,s0=s)fn('sl_w3c4_run')(p,s0,profile,'wave3','r1',slots)
verify<-function(q,p,slots,s0=s)fn('sl_w3c4_check')(q,p,s0,profile,'wave3','r1',slots)
hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-12,check.attributes=FALSE))
p<-make(s);full<-make(original)
check(full$identity$declared_units==8000L&&full$identity$declared_streams==16000L&&full$identity$config$capacity==16000L&&!full$registered_state_realized)
check(p$identity$declared_units==8L&&p$identity$declared_streams==16L&&p$identity$config$capacity==16L)
last<-fn('sl_w3c2_task_local')(full,7999L)
check(last$identity$unit$replicate==2000L&&identical(vapply(last$identity$streams,function(a)a$record$slot,integer(1)),c(15998L,15999L)))
check(identical(p$identity$coefficient_indices,list(1L,2L))&&identical(p$identity$coefficient_bits,list(hex(1),hex(-1))))
grid<-expand.grid(p=c(20L,100L),n=c(50L,100L),KEEP.OUT.ATTRS=FALSE)
reference<-function(){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    draw<-function(n){
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        state<<-parallel::nextRNGStream(state)
        sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos(2*pi*u[seq.int(2L,2L*n,2L)])
    }
    lapply(0:7,function(k){
        i<-k%/%2L+1L;n<-grid$n[i];p<-grid$p[i]
        x<-draw(n*p);e<-draw(n);X<-matrix(x,nrow=n,ncol=p,byrow=TRUE)
        beta<-c(1,-1,rep(0,p-2L));y<-as.vector(X%*%beta)+e
        list(x=x,e=e,y=y,n=n,p=p)
    })
}
ref<-reference();check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3C4 REGISTERED SCREENING AND INDEPENDENT SUPPORT REFERENCES\n');flush.console()
static<-fn('sl_w3c1_contracts')(s,profile,'wave3','r1')
a<-run(p,7:0)
check(a$status=='PerformanceAvailable'&&a$declared==8L&&a$recorded==8L&&!a$uncertainty_authorized&&!a$dispatch_authorized)
check(identical(a$identity$slots,0:7)&&identical(a$snapshot_id,hash(a$identity)))
losses<-integer(8L)
for(i in seq_along(a$receipts)){
    q<-a$receipts[[i]];r<-q$receipt;g<-r$generation$receipt;m<-r$screening$record;v<-ref[[i]];op<-a$operands[[i]]
    X<-matrix(v$x,nrow=v$n,ncol=v$p,byrow=TRUE)
    scores<-as.vector(abs(crossprod(X,v$y)))
    ranks<-vapply(seq_along(scores),function(j)1L+sum(scores>scores[j])+sum(scores==scores[j]&seq_along(scores)<j),integer(1))
    chosen<-as.integer(which(ranks<=2L));losses[i]<-as.integer(sum(xor(seq_len(v$p)%in%chosen,seq_len(v$p)%in%1:2)))
    check(identical(q$receipt_sha256,hash(r))&&identical(r$generation$receipt_sha256,hash(g))&&identical(r$screening_sha256,hash(m)))
    check(r$status=='Available'&&op$status=='Available'&&identical(r$loss,losses[i])&&identical(op$loss,losses[i]))
    check(close(fn('sl_w3c2_decode')(g$design,list(v$n,v$p)),v$x)&&close(fn('sl_w3c2_decode')(g$error,list(v$n)),v$e))
    check(close(fn('sl_w3c2_decode')(g$response,list(v$n)),v$y))
    check(close(fn('sl_c4_values')(m$method$score$outcome),scores)&&identical(unlist(m$method$selection$indices,use.names=FALSE),chosen))
    check(identical(r$custody$generation_sha256,r$generation$receipt_sha256)&&identical(r$custody$observations_sha256,hash(m$observation)))
    check(identical(m$observation$x_bits,as.list(vapply(g$design$payload$items,function(x)x$bits,character(1),USE.NAMES=FALSE)))&&identical(m$observation$y_bits,as.list(vapply(g$response$payload$items,function(x)x$bits,character(1),USE.NAMES=FALSE))))
    check(identical(op$target,m$evaluation$target)&&identical(op$estimate_port,m$method$port)&&m$method$access$status=='authorized'&&!m$method$access$oracle)
    check(m$evaluation$reference_access$status=='authorized'&&identical(m$evaluation$reference_indices,list(1L,2L)))
    check(g$design$start$record$slot==2L*(i-1L)&&g$error$start$record$slot==2L*(i-1L)+1L)
    check(identical(r$unit,op$unit)&&identical(r$unit,m$unit)&&!r$scientific_admission)
}
for(i in 1:4){
    row<-a$rows[[i]];ix<-(2L*i-1L):(2L*i)
    check(row$operation=='support_loss'&&row$status=='Available'&&row$declared==2L&&row$recorded==2L&&row$available==2L&&row$denominator==2L)
    check(row$value==mean(losses[ix])&&is.null(row$mcse)&&row$uncertainty$status=='UncertaintyPending')
    check(identical(row$target,static$scenarios[[i]]$truth$identity)&&identical(row$estimate_port,static$scenarios[[i]]$role$qualifiers$port))
    cat('W3C4 SCENARIO:',grid$n[i],grid$p[i],'losses',paste(losses[ix],collapse=','),'mean',row$value,'\n')
}
cat('W3C4 COHORT AND CUSTODY CONTROLS\n');flush.console()
z<-run(p,c(2L,0L,1L))
check(z$status=='PerformanceIncomplete'&&z$recorded==3L&&z$rows[[1]]$status=='Available'&&z$rows[[1]]$value==a$rows[[1]]$value)
check(z$rows[[2]]$status=='Withheld'&&z$rows[[2]]$recorded==1L&&z$rows[[2]]$available==1L&&is.null(z$rows[[2]]$denominator)&&is.null(z$rows[[2]]$value))
check(identical(z$receipts,a$receipts[1:3])&&identical(z$operands,a$operands[1:3]))
check(verify(z,p,0:2))
bad<-z;bad$rows[[1]]$value<-99;err(verify(bad,p,0:2))
operand<-fn('sl_w3c4_operand_local')
q<-a$receipts[[1]];q$receipt$loss<-99L;q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
q<-a$receipts[[1]];q$receipt$screening<-a$receipts[[2]]$receipt$screening;q$receipt$screening_sha256<-q$receipt$screening$sha256;q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
q<-a$receipts[[1]];q$receipt$generation$receipt$error$cursor$used<-0L;q$receipt$generation$receipt_sha256<-hash(q$receipt$generation$receipt);q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
q<-a$receipts[[1]];q$receipt$custody$observations_sha256<-'wrong';q$receipt_sha256<-hash(q$receipt);err(operand(q,p,static))
err(run(p,c(0L,0L)));err(run(p,8L));err(run(p,0))
bad<-p;bad$identity$replicates<-1L;err(run(bad,0L))
cat('W3C4 COMPLETE-COHORT REDUCTION REFERENCES\n');flush.console()
reduce<-fn('sl_w3c4_reduce_local')
# Exhaustive 4-unit cohorts: missing, zero, one or two losses. All compatible
# recorded counts included, independently compute the eligible mean or refusal.
gr<-expand.grid(rep(list(c(NA_real_,0,1,2)),4),KEEP.OUT.ATTRS=FALSE)
ncase<-0L
for(i in seq_len(nrow(gr))){
    v<-as.double(unlist(gr[i,],use.names=FALSE));A<-sum(!is.na(v))
    for(R in A:4){
        row<-reduce(v,4L,as.integer(R),4L)
        check(row$available==A&&row$recorded==R&&row$declared==4L)
        if(A==4L)check(row$status=='Available'&&row$denominator==4L&&row$value==sum(v)/4)
        else check(row$status=='Withheld'&&is.null(row$value)&&is.null(row$denominator)&&row$reason==if(R<4L)'incomplete_declared_cohort'else'incomplete_admitted_operands')
        ncase<-ncase+1L
    }
}
check(ncase==512L)
err(reduce(c(1,2.5),2L,2L,4L));err(reduce(c(0,5),2L,2L,4L));err(reduce(c(0,-1),2L,2L,4L));err(reduce(c(0,NaN),2L,2L,4L));err(reduce(c(0,1),2L,1L,4L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3C4 INHERITED W2C3 NONNEGATIVE MEAN REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w2c3-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3C4 SCOPED NATIVE REGISTERED SUPPORT LOSS PASS; %d assertions; eight actual reduced units, four independent support loss means, sixteen streams, 512 exhaustive cohort cases, strict replay and inherited W2C3 regression; no production campaign or durable ledger\n',k))
