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
srcs<-plans<-mds<-results<-vector('list',5L);compact_bytes<-0;native_bytes<-0
cat('W2G2 COMMON TASK EXECUTION AND INDEPENDENT OPERANDS\n');flush.console()
for(i in seq_along(programs)){
    s<-sl_read(file.path(root,'wave2',paste0(programs[[i]],'.study.siml')))
    check(identical(sha(s),reg$sha256[reg$program==programs[[i]]&reg$kind=='study']))
    txt<-rawToChar(s);Encoding(txt)<-'UTF-8';s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
    m<-if(i==1L)metadata(s)else NULL;p<-compile(s,m);c0<-context(p,s,m)
    a<-execute(p,s,0:3,m);ref<-reference(i)
    for(j in seq_along(a)){
        k0<-as.integer(j-1L);z<-a[[j]]$record;e<-z$evidence;t<-project(p,k0);q<-native(p,c0,s,k0);v<-ref[[j]]
        check(identical(a[[j]]$sha256,hash(z))&&identical(z$task_id,t$task_id)&&identical(z$plan_id,p$plan_id)&&identical(z$slot,k0))
        check(identical(a[[j]],compact(p,c0,t,q))&&identical(z$native_receipt_sha256,q$receipt_sha256))
        check(identical(z$unit$scenario,t$identity$selector$scenario)&&identical(z$unit$replicate,t$identity$selector$replicate)&&!z$ideal_law_exactness&&!z$dispatch_authorized)
        check(length(z$streams)==if(i==2L)2L else 1L)
        samples<-if(i==2L)list(q$receipt$observed,q$receipt$future)else list(q$receipt$sample)
        for(l in seq_along(samples)){
            b<-samples[[l]];st<-z$streams[[l]]
            check(identical(st$sample_sha256,hash(b))&&identical(st$primitive_steps,t$identity$streams[[l]]$record$request$budget))
            check(identical(st$slot,t$identity$streams[[l]]$record$slot)&&st$status=='Available')
            check(close(vapply(b$payload$items,function(x)decode(x$bits),numeric(1)),if(l==1L)v$x else v$y))
        }
        if(i==1L){
            check(e$kind=='test_decisions'&&identical(e$hypothesis_truth,v$mu==0)&&length(e$decisions)==2L)
            for(l in 1:2){
                d<-e$decisions[[l]]
                check(d$status=='RegisteredAdmitted'&&close(decode(d$statistic_bits),abs(v$stat[l]))&&close(decode(d$critical_bits),v$crit[l]))
                check(identical(d$decision,abs(v$stat[l])>v$crit[l]))
            }
        }else if(i==2L){
            check(e$kind=='prediction_loss'&&e$status=='RegisteredAdmitted'&&close(decode(e$prediction_bits),v$m)&&close(decode(e$future_bits),v$y))
            check(close(decode(e$squared_error_bits),(v$m-v$y)^2)&&close(decode(e$error_bits),v$m-v$y))
        }else if(i==3L){
            check(e$kind=='composed_coverage'&&e$status=='RegisteredAdmitted'&&close(vapply(e$interval_bits,decode,numeric(1)),v$ci))
            check(decode(e$truth_bits)==v$mu&&identical(e$membership,v$covered)&&nzchar(e$operation_sha256))
        }else if(i==4L){
            check(e$kind=='metric_squared_error'&&e$status=='Available'&&close(decode(e$estimate_bits),v$m)&&decode(e$truth_bits)==v$mu)
            check(close(decode(e$error_bits),v$m-v$mu)&&close(decode(e$squared_error_bits),(v$m-v$mu)^2))
        }else{
            check(e$kind=='failure_memberships'&&e$regular$status=='Valid'&&identical(e$regular$membership,v$covered))
            check(close(vapply(e$regular$interval_bits,decode,numeric(1)),v$ci)&&decode(e$truth_bits)==v$mu)
            check(close(decode(e$restricted$guard$spread_bits),v$sd))
            check(if(v$sd>=2)e$restricted$status=='Valid'&&identical(e$restricted$membership,v$covered) else e$restricted$status=='TerminalScientificFailure'&&is.null(e$restricted$membership)&&is.null(e$restricted$interval_bits))
        }
        cb<-as.numeric(object.size(a[[j]]));nb<-as.numeric(object.size(q));compact_bytes<-compact_bytes+cb;native_bytes<-native_bytes+nb
        check(cb<nb)
    }
    check(identical(execute(p,s,c(3L,0L),m),a[c(4L,1L)]))
    srcs[[i]]<-s;plans[[i]]<-p;mds[i]<-list(m);results[[i]]<-a
    cat('W2G2 COMMON PROFILE:',programs[[i]],'4 units;',sum(vapply(a,function(q)length(q$record$streams),integer(1))),'streams\n');flush.console()
}
cat('W2G2 COMPACT OBJECT BYTES:',compact_bytes,'NATIVE OBJECT BYTES:',native_bytes,'\n')
cat('W2G2 STRICT REPLAY AND WITHHELD OPERANDS\n');flush.console()
p<-plans[[5]];s<-srcs[[5]];a<-results[[5]]
check(fn('sl_w2g2_check')(a[1],p,s,profile,'wave2','r1',0L))
bad<-a[1];bad[[1]]$record$evidence$restricted$membership<-1L;bad[[1]]$sha256<-hash(bad[[1]]$record)
err(fn('sl_w2g2_check')(bad,p,s,profile,'wave2','r1',0L))
bad<-p;bad$identity$native_plan_id<-'bad';err(execute(bad,s,0L))
err(execute(p,s,c(0L,0L)));err(execute(p,s,12L));err(execute(p,s,0))
for(i in c(4L,5L)){
    txt<-rawToChar(srcs[[i]]);Encoding(txt)<-'UTF-8'
    s<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',txt,fixed=TRUE)))
    p<-compile(s);a<-execute(p,s,2L)[[1]]$record$evidence
    if(i==4L)check(a$status=='Withheld'&&a$reason=='ReferenceUnavailable'&&is.null(a$squared_error_bits)&&!is.null(a$estimate_bits))
    else check(a$regular$status=='Valid'&&is.null(a$regular$membership)&&is.null(a$truth_bits)&&is.null(a$restricted$membership))
}
# Custody mutation at the local adapter is not an external admission test.
p<-plans[[2]];s<-srcs[[2]];c0<-context(p,s);q<-native(p,c0,s,0L)
q$receipt$future$start$record<-q$receipt$observed$start$record;q$receipt_sha256<-hash(q$receipt)
err(compact(p,c0,project(p,0L),q))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2G2 SCOPED NATIVE COMMON TASK AND COMPACT EVIDENCE PASS; %d assertions; twenty selected scientific units across five profiles, independent Normal and physical operand references, native receipt and stream parity, compact projection, missing reference and strict replay; no durable ledger or full campaign\n',k))
