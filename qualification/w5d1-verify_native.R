args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind();hash<-fn('sl_w1e4_hash')
src<-lapply(c('ExtensionBase','ExtensionNext'),function(n)sl_read(file.path(root,'wave5',paste0(n,'.study.siml'))))
run<-function(a,b)fn('sl_w5d1_execute')(src[[1]],src[[2]],profile,'wave5','r1','r2',a,b)
os<-c(0L,2000L);ds<-c(0L,1L,2000L,3000L,6000L)
cat('W5D1 ACTUAL IN-CALL SELECTIVE EXECUTION\n');flush.console()
z<-run(os,ds)
check(identical(unname(z$identity$counts),c(2L,2L,2L,6L,2L,2L,1L)))
# Independent hash oracle, no invocation of the implementation helper.
hash2<-function(x)digest::digest(serialize(x,NULL,version=2),algo='sha256',serialize=FALSE)
fingerprints<-function(x)c(hash2(x$identity),hash2(x$origin),hash2(x$destination))
stored<-function(x)c(x$execution_id,x$identity$origin_sha256,x$identity$destination_sha256)
check(identical(stored(z),fingerprints(z)))
check(identical(z$identity$hash_encoding,'R-serialization-v2-local'))
# Compare compact/deferred vectors with explicitly realized equal values.
lazy<-list(seq_len(1000L),as.character(seq_len(1000L)))
material<-list(vapply(seq_len(1000L),function(i)i,integer(1)),vapply(seq_len(1000L),function(i)as.character(i),character(1)))
check(identical(lazy,material)&&identical(fn('sl_w5d1_hash')(lazy),hash2(material)))

check(!z$scientific_admission&&!z$aggregation_authorized&&!z$persistence_qualified&&!z$dispatch_authorized)
check(z$destination[['1']]$status=='Blocked'&&z$destination[['1']]$data_status=='OriginNotRetained'&&is.null(z$destination[['1']]$observation))
for(i in c('0','3000')){
    r<-z$destination[[i]]
    check(r$status=='CompletePreview'&&r$data_status=='ReusedOrigin')
    check(r$methods$Student$status=='ReusedMethod'&&is.null(r$methods$Student$local_candidate))
    check(r$methods$NormalApprox$status=='NewMethod'&&!is.null(r$methods$NormalApprox$local_candidate))
    o<-z$origin[[as.character(r$task$identity$allocation_record$slot)]]
    check(identical(r$observation,o$observation)&&identical(r$methods$Student$projection,o$projections$Student))
    check(!identical(r$methods$Student$roles,lapply(o$candidate$methods$Student$outputs,function(x)x$role)))
}
for(i in c('2000','6000')){
    r<-z$destination[[i]]
    check(r$status=='CompletePreview'&&r$data_status=='NewObservation')
    check(all(vapply(r$methods,function(m)m$status=='NewMethod'&&!is.null(m$local_candidate),logical(1))))
}
cat('W5D1 INDEPENDENT FULL RECOMPUTATION AND R REFERENCES\n');flush.console()
p<-fn('sl_w5b2_plan')(src[[1]],src[[2]],profile,'wave5','r1','r2')
ctx<-fn('sl_w5c1_context')(p,src[[1]],src[[2]],profile,'wave5','r1','r2')
decode<-fn('sl_a4_unhex')
for(i in c('0','2000','3000','6000')){
    r<-z$destination[[i]];u<-r$unit;slot<-r$task$identity$allocation_record$slot
    obs<-if(r$data_status=='ReusedOrigin')fn('sl_w5c1_origin_local')(ctx,slot)else fn('sl_w5c1_new_local')(ctx,u$scenario,u$replicate)
    check(identical(obs,r$observation))
    all_methods<-fn('sl_w5c2_values_local')(ctx$destination,src[[2]],profile,u$scenario,u$replicate,obs)
    x<-vapply(obs$sample$payload$items,function(a)decode(a$bits),numeric(1))
    for(m in names(r$methods)){
        a<-r$methods[[m]]
        check(identical(a$projection,fn('sl_w5c2_projection_local')(ctx$destination,u$scenario,m,all_methods)))
        vv<-unname(a$projection);q<-if(m=='Student')qt(.975,length(x)-1L)else qnorm(.975)
        ref<-mean(x)+c(-1,1)*q*sd(x)/sqrt(length(x))
        check(abs(decode(vv[[1]]$value$bits)-mean(x))<1e-12)
        check(max(abs(c(decode(vv[[2]]$value$lower_bits),decode(vv[[2]]$value$upper_bits))-ref))<1e-12)
    }
}
check(identical(stored(z),fingerprints(z)))
zz<-run(rev(os),rev(ds))
check(identical(stored(zz),fingerprints(zz)))
check(identical(stored(z),stored(zz)))
if(!identical(z,zz)){
    cat('W5D1 ORDER DIAGNOSTIC (original assertion retained)\n')
    report<-function(a,b,path,depth=0L){
        if(identical(a,b))return(invisible(NULL))
        cat('DIFF',path,':',paste(head(all.equal(a,b),4L),collapse='; '),'\n')
        if(is.list(a)&&is.list(b)&&identical(names(a),names(b))&&length(a)==length(b)&&depth<4L){
            for(i in seq_along(a)){
                nm<-if(is.null(names(a)))as.character(i)else names(a)[[i]]
                report(a[[i]],b[[i]],paste0(path,'/',nm),depth+1L)
            }
        }else if(is.atomic(a)&&is.atomic(b)&&length(a)<=8L&&length(b)<=8L){
            cat('LEFT:',paste(as.character(a),collapse='|'),'RIGHT:',paste(as.character(b),collapse='|'),'\n')
        }
    }
    report(z,zz,'execution')
    for(n in c('identity','origin','destination')){
        cat('HASH',n,'v3',hash(z[[n]]),hash(zz[[n]]),'v2',
            digest::digest(serialize(z[[n]],NULL,version=2),algo='sha256',serialize=FALSE),
            digest::digest(serialize(zz[[n]],NULL,version=2),algo='sha256',serialize=FALSE),'\n')
    }
    flush.console()
}
check(identical(z,zz))
check(identical(stored(zz),fingerprints(zz)))
err(run(c(0L,0L),ds));err(run(os,9000L));err(run(os,1))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W5D1 SCOPED NATIVE IN-CALL INCREMENTAL EXECUTION PASS; %d assertions; two origin datasets and methods reused without destination replay; two new datasets, six new method calls, one missing-origin refusal; independent recomputation parity; no persistence or admission\n',k))
