args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
original<-sl_read(file.path(root,'wave4','BootstrapMean.study.siml'))
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(original),sr$sha256[sr$program=='BootstrapMean'&sr$kind=='study']))
txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
plan<-function(s)fn('sl_w4b2_plan')(s,profile,'wave4','r1')
p<-plan(s);full<-plan(original);h<-p$identity
static<-fn('sl_w4b1_contracts')(s,profile,'wave4','r1')
task<-fn('sl_w4b2_task_local');hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex')
run<-function(slots,plan0=p)fn('sl_w4b2_execute')(plan0,s,profile,'wave4','r1',slots)
verify<-function(a,slots)fn('sl_w4b2_check')(a,p,s,profile,'wave4','r1',slots)
check(h$declared_units==12L&&h$declared_streams==24L&&h$declared_inner==11988L&&h$config$capacity==24L)
check(full$identity$declared_units==12000L&&full$identity$declared_streams==24000L&&full$identity$declared_inner==11988000L)
check(identical(h$config,p$outer$identity$config)&&identical(h$outer_plan_id,p$outer$plan_id)&&identical(p$plan_id,hash(h)))
check(!p$registered_state_realized&&!p$scientific_admission&&!p$dispatch_authorized)
for(i in seq_along(full$identity$blocks)){
    b<-full$identity$blocks[[i]]
    for(k0 in c(b$first_slot,b$last_slot)){
        t<-task(full,k0);u<-t$identity
        check(identical(t$task_id,hash(u))&&u$unit$replicate==k0-b$first_slot+1L)
        check(identical(vapply(u$streams,function(r)r$slot,integer(1)),as.integer(c(2L*k0,2L*k0+1L))))
        check(identical(vapply(u$streams,function(r)r$request$address$role,character(1)),c('data','resampling')))
        check(u$streams[[2]]$request$budget==999L*b$count*4L&&!t$state_realized)
    }
}
cat('W4B2 INDEPENDENT INDEX MAPPING AND EXHAUSTION FIXTURES\n');flush.console()
map<-fn('sl_w4b2_indices_local');grid<-fn('sl_w4b1_grid_local')(7.0,3L)
# Exhaust all 7^4 possible child blocks. Independent first acceptable scan.
G<-expand.grid(rep(list(1:7),4),KEEP.OUT.ATTRS=FALSE)
for(i in seq_len(nrow(G))){
    v<-as.double(unlist(G[i,],use.names=FALSE));j<-which(v<=6)
    z<-map(v,grid)
    if(!length(j))check(z$status=='Unresolved'&&is.null(z$indices)&&z$first_failed==1L&&z$failed_count==1L)
    else check(z$status=='Available'&&identical(z$indices,as.integer(1+(v[j[1]]-1)%%3))&&z$attempts==j[1]&&z$failed_count==0L)
}
z<-map(c(1,2,3,4,7,7,7,7,7,6,7,7),grid)
check(z$status=='Unresolved'&&is.null(z$indices)&&z$first_failed==2L&&identical(z$attempts,c(1L,0L,2L)))
err(map(c(0,1,2,3),grid));err(map(c(1,2,3),grid));err(map(c(1,2,3,8),grid))
cat('W4B2 REGISTERED OUTER AND INNER STREAM REFERENCES\n');flush.console()
slots<-c(0L,4L,8L)
reference<-function(){
    prior<-seed();kind<-RNGkind()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    out<-list()
    for(slot in 0:8){
        if(slot %in% slots){
            n<-c(20L,50L,100L)[match(slot,slots)]
            assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
            x<-2*sqrt(-2*log(u[seq.int(1L,2L*n,by=2L)]))*cos(2*pi*u[seq.int(2L,2L*n,by=2L)])
            assign('.Random.seed',parallel::nextRNGStream(state),.GlobalEnv)
            numerators<-round(runif(999L*n*4L)*4294967088)
            M<-matrix(numerators,ncol=4L,byrow=TRUE);cut<-floor(4294967087/n)*n
            attempt<-max.col(M<=cut,ties.method='first');ok<-rowSums(M<=cut)>0
            attempt[!ok]<-0L
            idx<-if(all(ok))as.integer(1+(M[cbind(seq_len(nrow(M)),attempt)]-1)%%n)else NULL
            out[[length(out)+1L]]<-list(x=x,indices=idx,attempt=attempt,numerators=numerators,
                final_state=get('.Random.seed',.GlobalEnv)[-1L])
        }
        state<-parallel::nextRNGStream(parallel::nextRNGStream(state))
    };out
}
ref<-reference();a<-run(slots)
check(identical(before,seed())&&identical(kind,RNGkind()))
for(i in 1:3){
    q<-a[[i]];r<-q$receipt;v<-ref[[i]];t<-task(p,slots[i]);u<-t$identity;n<-u$procedure$count;z<-r$resampling
    check(identical(q$receipt_sha256,hash(r))&&identical(q$plan_id,p$plan_id)&&identical(r$task_id,t$task_id)&&identical(r$unit,u$unit))
    check(r$status=='ResamplingAvailable'&&z$status=='Available'&&!r$scientific_admission&&!r$ideal_law_exactness)
    check(identical(r$sample$start$record,u$streams[[1]])&&identical(z$start$record,u$streams[[2]])&&identical(z$cursor$record,u$streams[[2]]))
    x<-vapply(r$sample$payload$items,function(a)decode(a$bits),numeric(1),USE.NAMES=FALSE)
    check(isTRUE(all.equal(x,v$x,tolerance=2e-12,check.attributes=FALSE))&&identical(r$observation_sha256,hash(r$sample$payload)))
    check(identical(z$indices,v$indices)&&identical(z$shape,list(999L,n))&&identical(z$indices_sha256,hash(v$indices)))
    check(length(z$indices)==999L*n&&all(z$indices>=1L&z$indices<=n)&&identical(z$accepted_attempt_counts,tabulate(v$attempt,nbins=4L)))
    check(z$failed_count==0L&&is.null(z$first_failed)&&z$primitive_steps==999L*n*4L&&z$cursor$used==z$primitive_steps)
    state<-as.double(v$final_state);state[state<0]<-state[state<0]+2^32
    check(identical(z$cursor$state,state)&&r$method_access$status=='authorized'&&!r$method_access$oracle)
    for(c0 in z$chunks){
        ix<-seq.int(c0$first_offset+1L,c0$first_offset+c0$primitive_steps)
        check(identical(c0$numerators_sha256,hash(v$numerators[ix]))&&c0$failed_count==0L)
    }
    check(sum(vapply(z$chunks,function(c0)c0$primitive_steps,integer(1)))==z$primitive_steps)
    cat('W4B2 UNIT:',slots[i],'n',n,'inner',999L,'indices',length(z$indices),'steps',z$primitive_steps,'chunks',length(z$chunks),'\n');flush.console()
}
# Reconstruct the smallest actual unit once; preflight failures must not sample.
check(verify(a[1],0L));bad<-p;bad$identity$blocks[[1]]$inner_request$budget<-4L
err(run(0L,bad));err(run(c(0L,0L)));err(run(12L));err(run(0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W4B2 INHERITED SCALAR NORMAL SAMPLING REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w3b3-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4B2 SCOPED NATIVE REGISTERED RESAMPLING PASS; %d assertions; three actual outer units, 2997 inner resamples, 169830 indices, 679320 reserved inner primitive steps, 2401 exhaustive grid blocks, exact index and cursor references, inherited scalar sampling regression; no means, intervals or campaign\n',k))
