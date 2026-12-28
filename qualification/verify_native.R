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
reference<-function(i){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    draw<-function(n,mu,sigma){
        assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
        state<<-parallel::nextRNGStream(state)
        mu+sigma*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
    }
    lapply(0:3,function(k){
        mu<-if(k<2L)0 else if(i==1L).2 else 1
        x<-draw(20L,mu,if(i==1L)1 else 2)
        y<-if(i==2L)draw(1L,mu,2)else NULL
        m<-mean(x);sd0<-sd(x);ci<-m+c(-1,1)*qt(.975,19)*sd0/sqrt(20)
        list(mu=mu,x=x,y=y,m=m,sd=sd0,ci=ci,covered=as.integer(ci[1]<=mu&&mu<=ci[2]),
             stat=c(sqrt(20)*m/sd0,sqrt(20)*m),crit=c(qt(.975,19),qnorm(.975)))
    })
}
# Native W2G3 focused five-profile persistence. Existing W2G2 independent
# sampler/operand references reused; no full campaign.
start<-fn('sl_w2g3_start');restore<-fn('sl_w2g3_restore');run<-fn('sl_w2g3_run')
audit<-fn('sl_w2g3_audit');recover<-fn('sl_w2g3_recover');append<-fn('sl_w2g3_append_local')
validate<-fn('sl_w2g3_validate_local')
rehash<-function(q){q$sha256<-hash(q$record);q}
paths<-vector('list',5);srcs<-plans<-mds<-ctx<-vector('list',5)
cat('W2G3 FIVE PROFILE TRUSTED LOCAL LEDGER\n');flush.console()
for(i in seq_along(programs)){
    s<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.study.siml')))
    check(identical(sha(s),reg$sha256[reg$program==programs[[i]]&reg$kind=='study']))
    txt<-rawToChar(s);Encoding(txt)<-'UTF-8';s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
    m<-if(i==1L)metadata(s)else NULL;p<-compile(s,m);c0<-context(p,s,m);path<-tempfile('w2g3-')
    z<-start(path,p,s,profile,'wave2','r1',m)
    check(z$sequence==0L&&all(z$status=='Pending')&&all(z$attempts==0L)&&!z$dispatch_authorized)
    check(identical(z,restore(path,p,s,profile,'wave2','r1',m)))
    err(start(path,p,s,profile,'wave2','r1',m))
    err(run(path,p,s,profile,'wave2','r1',c(0L,12L),metadata=m))
    err(run(path,p,s,profile,'wave2','r1',c(0L,0L),metadata=m))
    err(run(path,p,s,profile,'wave2','r1',0,metadata=m))
    check(identical(z,restore(path,p,s,profile,'wave2','r1',m)))
    # Reversed selected order, including an explicit interruption before retry.
    z<-append(path,p,c0,z,'begin',2L,1L,list(retry=FALSE))
    check(z$status[3]=='Running'&&identical(z$active,list(slot=2L,attempt=1L)))
    check(identical(z,restore(path,p,s,profile,'wave2','r1',m)))
    err(run(path,p,s,profile,'wave2','r1',0L,metadata=m))
    z<-recover(path,p,s,profile,'wave2','r1','fixture_interruption',m)
    check(z$status[3]=='Interrupted'&&z$attempts[3]==1L&&is.null(z$active))
    err(run(path,p,s,profile,'wave2','r1',2L,metadata=m))
    err(run(path,p,s,profile,'wave2','r1',c(2L,0L),retry=TRUE,metadata=m))
    z<-run(path,p,s,profile,'wave2','r1',2L,retry=TRUE,metadata=m)
    if(z$status[3]!='Recorded')stop('retry interrupted: ',readRDS(file.path(path,sprintf('e-%06d.rds',z$sequence)))$record$detail$reason)
    z<-run(path,p,s,profile,'wave2','r1',0L,metadata=m)
    if(z$status[1]!='Recorded')stop('execution interrupted: ',readRDS(file.path(path,sprintf('e-%06d.rds',z$sequence)))$record$detail$reason)
    check(z$sequence==6L&&identical(z$status[c(1L,3L)],rep('Recorded',2))&&identical(z$attempts[c(1L,3L)],c(1L,2L)))
    check(identical(z,restore(path,p,s,profile,'wave2','r1',m)))
    err(run(path,p,s,profile,'wave2','r1',c(1L,0L),metadata=m))
    err(audit(path,p,s,profile,'wave2','r1',1L,m))
    check(audit(path,p,s,profile,'wave2','r1',c(2L,0L),m))
    direct<-execute(p,s,c(2L,0L),m)
    check(identical(z$terminal[c(3L,1L)],direct))
    ref<-reference(i)
    for(j in c(1L,3L)){
        q<-z$terminal[[j]];e<-q$record$evidence;v<-ref[[j]]
        check(validate(q,p,as.integer(j-1L),c0))
        if(i==1L){check(identical(e$hypothesis_truth,v$mu==0));for(l in 1:2)check(identical(e$decisions[[l]]$decision,abs(v$stat[l])>v$crit[l]))}
        if(i==2L)check(close(decode(e$squared_error_bits),(v$m-v$y)^2))
        if(i==3L)check(identical(e$membership,v$covered))
        if(i==4L)check(close(decode(e$squared_error_bits),(v$m-v$mu)^2))
        if(i==5L){check(identical(e$regular$membership,v$covered));check(if(v$sd>=2)e$restricted$status=='Valid' else e$restricted$status=='TerminalScientificFailure')}
        bad<-q;bad$record$task_id<-paste(rep('0',64),collapse='');err(validate(rehash(bad),p,as.integer(j-1L),c0))
        bad<-q;bad$record$streams[[1]]$slot<-999L;err(validate(rehash(bad),p,as.integer(j-1L),c0))
        bad<-q
        if(i==1L)bad$record$evidence$decisions[[1]]$decision<-!e$decisions[[1]]$decision
        if(i==2L||i==4L)bad$record$evidence$squared_error_bits<-fn('sl_a4_hex')(decode(e$squared_error_bits)+1)
        if(i==3L)bad$record$evidence$membership<-1L-e$membership
        if(i==5L)bad$record$evidence$regular$membership<-1L-e$regular$membership
        err(validate(rehash(bad),p,as.integer(j-1L),c0))
    }
    # Tamper a rehashed final event: structural validator, not just hash chain.
    f<-file.path(path,'e-000006.rds');ev<-readRDS(f);bad<-ev
    bad$record$detail$record$native_plan_id<-'bad';bad$record$detail<-rehash(bad$record$detail);bad$sha256<-hash(bad$record)
    saveRDS(bad,f,version=3,compress=FALSE);err(restore(path,p,s,profile,'wave2','r1',m))
    saveRDS(ev,f,version=3,compress=FALSE)
    # Missing interior checkpoint must fail, orphan must not become a result.
    f2<-file.path(path,'e-000002.rds');tmp<-readRDS(f2);unlink(f2)
    err(restore(path,p,s,profile,'wave2','r1',m));saveRDS(tmp,f2,version=3,compress=FALSE)
    orphan<-file.path(path,'.simlang-w1g3-fixture');writeLines('incomplete',orphan)
    a<-restore(path,p,s,profile,'wave2','r1',m);check(identical(a$orphans,basename(orphan))&&identical(a$terminal,z$terminal))
    unlink(orphan);check(identical(z,restore(path,p,s,profile,'wave2','r1',m)))
    f<-file.path(path,'header.rds');h0<-readRDS(f);h1<-h0;h1$plan_id<-'different'
    saveRDS(h1,f);err(restore(path,p,s,profile,'wave2','r1',m));saveRDS(h0,f,version=3,compress=FALSE)
    check(identical(z,restore(path,p,s,profile,'wave2','r1',m)))
    # Structurally well-formed but false sample fingerprint: restore is not authenticity.
    f<-file.path(path,'e-000006.rds');ev<-readRDS(f);bad<-ev
    bad$record$detail$record$streams[[1]]$sample_sha256<-paste(rep('0',64),collapse='')
    bad$record$detail<-rehash(bad$record$detail);bad$sha256<-hash(bad$record);saveRDS(bad,f,version=3,compress=FALSE)
    check(restore(path,p,s,profile,'wave2','r1',m)$status[1]=='Recorded')
    err(audit(path,p,s,profile,'wave2','r1',0L,m));saveRDS(ev,f,version=3,compress=FALSE)
    paths[[i]]<-path;srcs[[i]]<-s;plans[[i]]<-p;mds[i]<-list(m);ctx[[i]]<-c0
    cat('W2G3 PROFILE:',programs[[i]],'2 recorded units; 3 attempts; structural restore and explicit audit\n');flush.console()
}
for(i in c(4L,5L)){
    txt<-rawToChar(srcs[[i]]);Encoding(txt)<-'UTF-8';s<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',txt,fixed=TRUE)))
    p<-compile(s);path<-tempfile('w2g3-missing-');start(path,p,s,profile,'wave2','r1')
    z<-run(path,p,s,profile,'wave2','r1',2L)
    if(z$status[3]!='Recorded')stop('missing-reference execution interrupted: ',readRDS(file.path(path,sprintf('e-%06d.rds',z$sequence)))$record$detail$reason)
    e<-z$terminal[[3]]$record$evidence
    if(i==4L)check(e$status=='Withheld'&&e$reason=='ReferenceUnavailable'&&is.null(e$squared_error_bits)&&!is.null(e$estimate_bits))
    else check(e$regular$status=='Valid'&&is.null(e$truth_bits)&&is.null(e$regular$membership))
    check(identical(z,restore(path,p,s,profile,'wave2','r1')))
    unlink(path,recursive=TRUE)
}
# Old W1 header/state defaults remain available, and no RNG state escaped.
check(identical(fn('sl_w1g3_header')(plans[[1]]$native)$schema,'SimLang-W1G3-ledger-v0.1'))
check(identical(prior,seed())&&identical(kind,RNGkind()))
for(path in paths)unlink(path,recursive=TRUE)
cat(sprintf('W2G3 SCOPED NATIVE TRUSTED LOCAL SCIENTIFIC LEDGER PASS; %d assertions; five reduced profiles, twelve recorded scientific units, interruption and explicit retry, independent operands, checkpoint corruption, missing references, structural restore and explicit scientific replay; no full campaign or concurrency guarantee\n',k))
