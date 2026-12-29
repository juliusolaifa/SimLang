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
run<-function(p,slots,s0=s)fn('sl_w3c2_execute')(p,s0,profile,'wave3','r1',slots)
verify<-function(q,p,slots,s0=s)fn('sl_w3c2_check')(q,p,s0,profile,'wave3','r1',slots)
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
cat('W3C2 INDEPENDENT MULTIVARIATE COMPONENT AND RESPONSE REFERENCES\n');flush.console()
a<-run(p,0:7)
for(i in seq_along(a)){
    q<-a[[i]];r<-q$receipt;v<-ref[[i]];t<-fn('sl_w3c2_task_local')(p,as.integer(i-1L))
    check(identical(q$receipt_sha256,hash(r))&&identical(r$task_id,t$task_id)&&r$status=='ObservedDataAvailable')
    check(!r$ideal_law_exactness&&!r$scientific_admission&&!r$dispatch_authorized)
    check(identical(r$unit,t$identity$unit)&&identical(q$plan_id,p$plan_id))
    for(j in 1:2){
        b<-if(j==1L)r$design else r$error;st<-t$identity$streams[[j]]
        check(identical(b$start$record,st$record)&&identical(b$cursor$record,st$record)&&b$start$used==0L&&b$cursor$used==st$law$budget)
        check(b$primitive_steps==st$law$budget&&length(b$numerators)==st$law$budget)
        check(identical(st$record$slot,as.integer(2L*(i-1L)+j-1L)))
        check(close(fn('sl_w3c2_decode')(b,st$law$shape),if(j==1L)v$x else v$e))
    }
    check(identical(r$design$payload$shape,list(v$n,v$p))&&identical(r$error$payload$shape,list(v$n)))
    check(identical(r$design$type,fn('sl_c_type')('Real',list(fn('sl_c_dim')(v$n),fn('sl_c_dim')(v$p)))))
    check(close(fn('sl_w3c2_decode')(r$response,list(v$n)),v$y))
    check(identical(names(r$observed),c('X','y'))&&identical(r$observed$X$payload,r$design$payload)&&identical(r$observed$y$payload,r$response$payload))
    cat('W3C2 UNIT:',i-1L,'shape',v$n,v$p,'primitive steps',r$design$primitive_steps+r$error$primitive_steps,'\n')
}
check(identical(run(p,c(7L,0L)),a[c(8L,1L)]))
check(verify(a[1],p,0L))
bad<-a[1];bad[[1]]$receipt$design$payload$shape<-list(20L,50L);bad[[1]]$receipt_sha256<-hash(bad[[1]]$receipt);err(verify(bad,p,0L))
bad<-p;bad$identity$blocks[[1]]$streams[[1]]$law$budget<-1L;err(run(bad,0L))
err(run(p,c(0L,0L)));err(run(p,8L));err(run(p,0))
response<-fn('sl_w3c2_response_local')
z<-response(c(1,2,3,4,5,6),c(1,2),2L,3L,c(1L,3L),c(2,-1))
check(identical(fn('sl_w3c2_decode')(z,list(2L)),c(0,4)))
z<-response(c(.Machine$double.xmax,1),0.0,1L,2L,1L,2.0)
check(z$status=='Unavailable'&&is.null(z$payload))
err(response(c(1,2),0.0,1L,2L,c(1L,1L),c(1,2)))
err(response(c(1,2),0.0,1L,2L,3L,1.0))
err(make(charToRaw(enc2utf8(sub('values = [1, -1]','values = [0.1, -1]',rawToChar(s),fixed=TRUE)))))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3C2 SCOPED NATIVE IDENTITY MVNORMAL AND OBSERVATIONS PASS; %d assertions; eight actual reduced units across four matrix shapes, sixteen registered streams, independent Normal and response references, fixed budgets, row-major evidence and strict replay; no screening or arbitrary covariance\n',k))
