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
s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 1',txt,fixed=TRUE)))
make<-function(s)fn('sl_w3d2_plan')(s,profile,'wave3','r1')
run<-function(p,slots,s0=s)fn('sl_w3d2_execute')(p,s0,profile,'wave3','r1',slots)
verify<-function(q,p,slots,s0=s)fn('sl_w3d2_check')(q,p,s0,profile,'wave3','r1',slots)
hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex');hex<-fn('sl_a4_hex')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=3e-12,check.attributes=FALSE))
p<-make(s);full<-make(original)
check(full$identity$declared_units==24000L&&full$identity$declared_streams==48000L&&full$identity$config$capacity==48000L&&!full$registered_state_realized)
check(p$identity$declared_units==12L&&p$identity$declared_streams==24L&&p$identity$config$capacity==24L&&p$identity$shared_observations)
last<-fn('sl_fixed_two_component_task_local')(full,23999L)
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
    lapply(seq_len(nrow(grid)),function(i){
        n<-grid$n[i];x<-draw(n)
        if(grid$law[i]=='Normal')e<-draw(n) else{
            z<-matrix(draw(4L*n),nrow=n,ncol=4L,byrow=TRUE)
            e<-z[,1L]/sqrt(rowSums(z[,2:4,drop=FALSE]^2)/3)
        }
        list(x=x,e=e,y=grid$beta[i]*x+e)
    })
}
ref<-reference();check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3D2 FIXED NORMAL AND STUDENT-T3 INDEPENDENT REFERENCES\n');flush.console()
a<-run(p,0:11)
for(i in seq_along(a)){
    q<-a[[i]];r<-q$receipt;v<-ref[[i]];t<-fn('sl_fixed_two_component_task_local')(p,as.integer(i-1L))
    n<-grid$n[i];law<-grid$law[i];block<-p$identity$blocks[[i]]
    check(identical(q$receipt_sha256,hash(r))&&identical(r$task_id,t$task_id)&&r$status=='ObservedDataAvailable')
    check(identical(r$unit,t$identity$unit)&&identical(q$plan_id,p$plan_id)&&!r$ideal_law_exactness&&!r$scientific_admission&&!r$dispatch_authorized)
    check(block$error_law==law&&decode(block$slope_bits)==grid$beta[i]&&identical(r$observation_sha256,hash(r$observed)))
    for(j in 1:2){
        b<-if(j==1L)r$design else r$error;st<-t$identity$streams[[j]]
        expected<-as.integer(n*if(j==2L&&law=='StudentT3')8L else 2L)
        check(identical(b$start$record,st$record)&&identical(b$cursor$record,st$record)&&b$start$used==0L&&b$cursor$used==expected)
        check(b$primitive_steps==expected&&length(b$numerators)==expected&&st$record$request$budget==expected)
        check(identical(st$record$slot,as.integer(2L*(i-1L)+j-1L))&&identical(b$contract,st$law$contract))
        check(close(fn('sl_w3c2_decode')(b,list(n)),if(j==1L)v$x else v$e))
    }
    check(close(fn('sl_w3c2_decode')(r$response,list(n)),v$y))
    check(identical(names(r$observed),c('x','y'))&&identical(r$observed$x$payload,r$design$payload)&&identical(r$observed$y$payload,r$response$payload))
    cat('W3D2 UNIT:',i-1L,'n',n,'slope',grid$beta[i],'law',law,'primitive steps',r$design$primitive_steps+r$error$primitive_steps,'\n')
}
check(identical(run(p,c(11L,0L)),a[c(12L,1L)]))
check(verify(a[2],p,1L))
bad<-a[2];bad[[1]]$receipt$error$cursor$used<-0L;bad[[1]]$receipt_sha256<-hash(bad[[1]]$receipt);err(verify(bad,p,1L))
bad<-p;bad$identity$blocks[[2]]$streams[[2]]$law$budget<-1L;err(run(bad,1L))
bad<-p;bad$identity$blocks[[2]]$slope_bits<-hex(2);err(run(bad,1L))
err(run(p,c(0L,0L)));err(run(p,12L));err(run(p,0))
cat('W3D2 TRANSFORM AND RESPONSE CONTROLS\n');flush.console()
t3<-fn('sl_w3d2_student3_transform')
# deterministic independent fixtures, not a goodness-of-fit campaign
for(i in 1:32){
    u<-as.double(((seq_len(8)*17L+i*23L)%%97L)+1L)/98
    z<-sqrt(-2*log(u[c(1,3,5,7)]))*cos(2*pi*u[c(2,4,6,8)])
    check(close(t3(as.list(u))$value,z[1]/sqrt(sum(z[2:4]^2)/3)))
}
err(t3(as.list(rep(0,8))));err(t3(as.list(rep(.5,7))))
response<-fn('sl_w3d2_response_local')
z<-response(c(1,2),c(3,4),0.0,2L);check(identical(fn('sl_w3c2_decode')(z,list(2L)),c(3,4)))
z<-response(c(1,2),c(3,4),-2.0,2L);check(identical(fn('sl_w3c2_decode')(z,list(2L)),c(1,0)))
z<-response(c(.Machine$double.xmax),0.0,2.0,1L);check(z$status=='Unavailable'&&is.null(z$payload))
err(response(c(1,2),0.0,1.0,2L))
err(make(charToRaw(enc2utf8(sub('[0, 0.5, 1]','[0, 0.1, 1]',rawToChar(s),fixed=TRUE)))))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3D2 INHERITED W3C2 FIXED-TRANSFORM AND ALLOCATION REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w3c2-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3D2 SCOPED NATIVE MIXED REGRESSION GENERATION PASS; %d assertions; twelve actual reduced units, 24 registered streams, independent Normal and StudentT3 references, 32 transform fixtures, shared observations, fixed budgets, strict replay and inherited W3C2 regression; no external fits or full campaign\n',k))
