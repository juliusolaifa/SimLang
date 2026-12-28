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
srcs<-plans<-mds<-vector('list',5L);total<-0L;streams<-0L
cat('W2G1 FIVE REGISTERED SOURCE AND NATIVE PLAN REFERENCES\n');flush.console()
for(i in seq_along(programs)){
    name<-programs[[i]];s<-sl_read(file.path(root,'wave2',paste0(name,'.study.siml')))
    check(identical(sha(s),reg$sha256[reg$program==name&reg$kind=='study']))
    m<-if(i==1L)metadata(s)else NULL
    p<-compile(s,m);h<-p$identity
    native<-if(i==1L)fn(native_names[[i]])(s,profile,'wave2','r1',m)else fn(native_names[[i]])(s,profile,'wave2','r1')
    check(identical(p$native,native)&&identical(h$native_plan_id,native$plan_id))
    check(identical(h$capability,caps[[i]])&&identical(p$plan_id,hash(h)))
    check(h$declared_units==12000L&&h$replication$replicates==2000L&&length(h$scenario_order)==6L)
    mult<-if(i==2L)2L else 1L
    check(h$declared_streams==12000L*mult&&h$config$capacity==h$declared_streams&&h$streams_per_unit==mult)
    check(!p$registered_state_realized&&!p$scientific_admission&&!p$dispatch_authorized&&identical(h$config,native$identity$config))
    check(identical(h$source_sha256,sha(s))&&identical(h$study,key(name,'study','study')))
    check(length(h$methods)==c(2,1,1,1,2)[i]&&length(h$evaluations)==c(5,1,1,2,6)[i])
    for(j in 1:6){
        b<-h$blocks[[j]];check(b$first_slot==(j-1L)*2000L&&b$last_slot==j*2000L-1L&&identical(b$scenario,h$scenario_order[[j]]))
        for(slot in c(b$first_slot,b$last_slot)){
            t<-project(p,slot);u<-t$identity
            check(identical(t$task_id,hash(u))&&identical(u$plan_id,p$plan_id)&&identical(u$slot,slot))
            check(u$selector$replicate==slot-b$first_slot+1L&&identical(u$selector$scenario,b$scenario))
            check(!t$state_realized&&!t$dispatch_authorized&&length(u$streams)==mult)
            for(l in seq_along(u$streams)){
                rec<-u$streams[[l]]$record;tmpl<-b$streams[[l]]$request_template
                a<-tmpl$address;a$replicate<-u$selector$replicate
                check(identical(rec$request$address,a)&&rec$slot==slot*mult+l-1L&&identical(rec$request$contract,tmpl$contract)&&identical(rec$request$budget,tmpl$budget))
                check(!rec$state_realized&&!rec$consumption_qualified)
                if(i==1L)check(identical(rec,fn('sl_w1g1_task_local')(native,slot)$prospective_record))
            }
        }
    }
    if(i==2L){
        t<-project(p,11999L);check(identical(vapply(t$identity$streams,function(x)x$visibility,character(1)),c('observed','generator_private')))
        c1<-fn('sl_w2c1_contracts')(s,profile,'wave2','r1')
        u<-fn('sl_w2c1_unit')(c1,h$scenario_order[[6]],2000L)
        check(identical(t$identity$streams[[1]]$record$request$address,u$observed_address)&&identical(t$identity$streams[[2]]$record$request$address,u$future_address))
    }
    a<-select(p,s,c(11999L,0L),m)
    check(identical(a,list(project(p,11999L),project(p,0L))))
    check(identical(a[[2]],project(p,0L)))
    srcs[[i]]<-s;plans[[i]]<-p;mds[i]<-list(m)
    total<-total+h$declared_units;streams<-streams+h$declared_streams
    cat('W2G1 REGISTERED PLAN:',name,h$capability,h$declared_units,h$declared_streams,'\n');flush.console()
}
check(total==60000L&&streams==72000L)
check(!anyDuplicated(vapply(plans,function(p)p$plan_id,character(1))))
cat('W2G1 CAPABILITY RENAMING AND REDUCED ROSTER CONTROLS\n');flush.console()
for(i in seq_along(programs)){
    txt<-rawToChar(srcs[[i]]);Encoding(txt)<-'UTF-8'
    newname<-paste0('RenamedStudy',i)
    txt<-sub(paste('study',programs[[i]]),paste('study',newname),txt,fixed=TRUE)
    txt<-sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)
    s<-charToRaw(enc2utf8(txt));m<-if(i==1L)metadata(s,newname)else NULL
    p<-compile(s,m);check(p$identity$capability==caps[[i]]&&p$identity$declared_units==12L)
    check(identical(p$identity$scenario_order,plans[[i]]$identity$scenario_order))
    t<-project(p,11L);check(t$identity$selector$replicate==2L&&t$identity$streams[[1]]$record$slot==if(i==2L)22L else 11L)
    check(!identical(p$plan_id,plans[[i]]$plan_id))
}
cat('W2G1 STRICT SOURCE PLAN AND TASK REPLAY CONTROLS\n');flush.console()
p<-plans[[5]];s<-srcs[[5]]
check(fn('sl_w2g1_check')(p,s,profile,'wave2','r1'))
a<-select(p,s,c(0L,11999L));check(fn('sl_w2g1_task_check')(a,p,s,profile,'wave2','r1',c(0L,11999L)))
bad<-a;bad[[1]]$identity$streams[[1]]$record$slot<-1L;bad[[1]]$task_id<-hash(bad[[1]]$identity)
err(fn('sl_w2g1_task_check')(bad,p,s,profile,'wave2','r1',c(0L,11999L)))
bad<-p;bad$identity$streams_per_unit<-2L;bad$plan_id<-hash(bad$identity);err(select(bad,s,0L))
bad<-p;bad$native$identity$replicates<-1L;err(select(bad,s,0L))
err(select(p,s,c(0L,0L)));err(select(p,s,12000L));err(select(p,s,0))
err(compile(srcs[[1]]));err(compile(srcs[[2]],mds[[1]]))
err(compile(sl_read(file.path(root,'NormalMean.study.siml'))))
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
err(compile(charToRaw(enc2utf8(sub('minimum = 2','minimum = 3',txt,fixed=TRUE)))))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2G1 SCOPED NATIVE COMMON PLAN AND TASK CONTRACT PASS; %d assertions; five registered full prospective plans, 60000 scientific units, 72000 logical streams, native allocation parity, renamed reduced plans and strict replay; no sampling or persistence\n',k))
