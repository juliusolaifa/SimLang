args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind();hash<-fn('sl_w1e4_hash')
src<-lapply(c('ExtensionBase','ExtensionNext'),function(n)sl_read(file.path(root,'wave5',paste0(n,'.study.siml'))))
p<-fn('sl_w5b2_plan')(src[[1]],src[[2]],profile,'wave5','r1','r2')
context<-fn('sl_w5c1_context')(p,src[[1]],src[[2]],profile,'wave5','r1','r2')
ids<-names(p$identity$rows);origin<-function(k)fn('sl_w5c1_origin_local')(context,k)
link<-function(i,j,r)fn('sl_w5c1_link_local')(context,ids[[i]],j,r)
fresh<-function(i,j)fn('sl_w5c1_new_local')(context,ids[[i]],j)
cat('W5C1 SOURCE-BOUND OBSERVATION REPLAY\n');flush.console()
r1<-origin(0L);r2<-origin(2000L);r3<-origin(3999L)
f1<-fresh(1L,2001L);f2<-fresh(2L,2001L);f3<-fresh(3L,1L)
rs<-list(r1,r2,r3,f1,f2,f3);slots<-c(0L,2000L,3999L,4000L,5000L,6000L)
for(i in seq_along(rs)){
    r<-rs[[i]];s<-r$sample
    check(r$identity$status=='Available'&&identical(r$receipt_id,hash(r$identity)))
    check(identical(r$identity$sample_sha256,hash(s))&&identical(s$start$record,r$identity$record))
    check(identical(s$cursor$record,r$identity$record)&&s$cursor$used==2L*s$count&&s$start$used==0L)
    check(r$identity$record$slot==slots[[i]]&&!r$ideal_law_exactness&&!r$scientific_admission&&!r$method_reuse_authorized)
}
for(z in list(link(1,1L,r1),link(2,1L,r2),link(2,2000L,r3))){
    check(z$observation_link_verified&&z$identity$status=='VerifiedObservationLink'&&identical(z$link_id,hash(z$identity)))
    check(identical(z$identity$observation_sha256,hash(z$receipt$sample$payload))&&!z$scientific_admission&&!z$method_reuse_authorized&&!z$dispatch_authorized)
    check(!identical(z$identity$destination_contract,z$receipt$identity$owner_contract))
}
check(identical(before,seed())&&identical(kind,RNGkind()))
# Independent native R stream and uniform oracle, direct Normal transform.
local({
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(before)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',before,.GlobalEnv)})
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv)
    for(i in 0:6000){
        j<-match(i,slots)
        if(!is.na(j)){
            r<-rs[[j]]$sample;assign('.Random.seed',s,.GlobalEnv);u<-runif(2L*r$count)
            v<-2*sqrt(-2*log(u[seq.int(1L,length(u),2L)]))*cos(2*pi*u[seq.int(2L,length(u),2L)])
            x<-vapply(r$payload$items,function(y)fn('sl_a4_unhex')(y$bits),numeric(1))
            check(max(abs(x-v))<1e-12)
            check(identical(as.double(round(u/fn('sl_5b_norm'))),r$numerators))
        }
        if(i<6000L)s<-parallel::nextRNGStream(s)
    }
})
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W5C1 MUTATION AND EXTERNAL REPLAY CONTROLS\n');flush.console()
err(link(1,2L,r1));err(link(2,1L,r1));err(link(1,2001L,r1));err(fresh(1,1L))
bad<-r1;bad$sample$payload$items[[1]]$bits<-bad$sample$payload$items[[2]]$bits
bad$identity$sample_sha256<-hash(bad$sample);bad$receipt_id<-hash(bad$identity);err(link(1,1L,bad))
bad<-r1;bad$sample$numerators[1]<-bad$sample$numerators[1]+1
bad$identity$sample_sha256<-hash(bad$sample);bad$receipt_id<-hash(bad$identity);err(link(1,1L,bad))
bad<-r1;bad$identity$software_manifest_sha256<-paste(rep('0',64),collapse='');bad$receipt_id<-hash(bad$identity);err(link(1,1L,bad))
z<-fn('sl_w5c1_verify')(p,src[[1]],src[[2]],profile,'wave5','r1','r2',ids[[1]],1L,r1)
check(identical(z,link(1,1L,r1)))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W5C1 SCOPED NATIVE OBSERVATION RECEIPT PASS; %d assertions; six actual represented samples, three origin links, independent R uniforms and Normal transform, replay and mutation controls; same software prospective lineage only, no method reuse or scientific admission\n',k))
