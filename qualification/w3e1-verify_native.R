args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
hash<-fn('sl_w1e4_hash');sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
programs<-c('QuadraticOptimization','SupportRecovery','RegressionComparison')
caps<-c('quadratic','support_recovery','regression_comparison')
native_names<-c('sl_w3b3_plan','sl_w3c2_plan','sl_w3d5_plan')
scenarios<-c(6L,4L,12L);units<-c(12000L,8000L,24000L);multiplicity<-c(1L,2L,2L)
reg<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
compile<-function(s)fn('sl_w3e1_compile')(s,profile,'wave3','r1')
select<-function(p,s,slots)fn('sl_w3e1_select')(p,s,profile,'wave3','r1',slots)
project<-fn('sl_w3e1_task_local')
plans<-srcs<-vector('list',3L);total<-streams<-0L
cat('W3E1 NATIVE PLAN AND STREAM ALLOCATION REFERENCES\n');flush.console()
for(i in 1:3){
    s<-sl_read(file.path(root,'wave3',paste0(programs[i],'.study.siml')))
    check(identical(sha(s),reg$sha256[reg$program==programs[i]&reg$kind=='study']))
    p<-compile(s);h<-p$identity;n<-fn(native_names[i])(s,profile,'wave3','r1')
    g<-if(i==3L)n$generation else n
    check(identical(p$native,n)&&identical(h$native_plan_id,n$plan_id)&&identical(h$generation_plan_id,g$plan_id))
    check(h$capability==caps[i]&&identical(p$plan_id,hash(h))&&identical(h$source_sha256,sha(s)))
    check(h$declared_units==units[i]&&length(h$scenario_order)==scenarios[i]&&h$replication$replicates==2000L)
    check(h$declared_streams==units[i]*multiplicity[i]&&h$streams_per_unit==multiplicity[i]&&identical(h$config,g$identity$config))
    check(!p$registered_state_realized&&!p$scientific_admission&&!p$dispatch_authorized)
    check(length(h$methods)==c(1,1,2)[i]&&length(h$evaluations)==c(1,1,5)[i])
    if(i==3L)check(identical(h$adapter_registry_id,n$registry$registry_id))else check(is.null(h$adapter_registry_id))
    for(j in seq_len(scenarios[i])){
        b<-h$blocks[[j]];check(b$first_slot==(j-1L)*2000L&&b$last_slot==j*2000L-1L&&identical(b$scenario,h$scenario_order[[j]]))
        for(slot in c(b$first_slot,b$last_slot)){
            t<-project(p,slot);u<-t$identity
            check(identical(t$task_id,hash(u))&&identical(u$plan_id,p$plan_id)&&identical(u$slot,slot))
            check(u$selector$replicate==slot-b$first_slot+1L&&identical(u$selector$scenario,b$scenario))
            check(!t$state_realized&&!t$dispatch_authorized&&length(u$streams)==multiplicity[i])
            for(k0 in seq_along(u$streams)){
                st<-u$streams[[k0]];rec<-st$record
                check(rec$slot==slot*multiplicity[i]+k0-1L&&rec$request$address$replicate==u$selector$replicate&&identical(rec$request$address$scenario,b$scenario))
                check(!rec$state_realized&&!rec$consumption_qualified)
                if(i==1L){
                    l<-g$identity$laws[[j]]
                    check(rec$request$budget==2L*l$count&&identical(rec$request$contract,l$law$contract)&&identical(st$shape,list(l$count)))
                    check(identical(rec$request$address,fn('sl_5a_address')('wave3',b$scenario,u$selector$replicate,'data',fn('sl_i3_path')(fn('sl_key_token')(g$identity$study),'X'))))
                }else{
                    nt<-fn('sl_fixed_two_component_task_local')(g,slot)
                    check(identical(rec,nt$identity$streams[[k0]]$record)&&identical(st$shape,nt$identity$streams[[k0]]$law$shape))
                    check(identical(u$native_generation_task_id,nt$task_id)&&identical(st$algorithm,nt$identity$streams[[k0]]$law$algorithm))
                    check(st$visibility==c('observed','generator_private')[k0])
                }
            }
        }
    }
    slots<-c(units[i]-1L,0L);a<-select(p,s,slots)
    check(identical(a,lapply(slots,function(k0)project(p,k0))))
    txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
    reduced<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',sub(paste('study',programs[i]),paste('study',paste0('Renamed',i)),txt,fixed=TRUE),fixed=TRUE)))
    z<-compile(reduced)
    check(z$identity$capability==caps[i]&&z$identity$declared_units==2L*scenarios[i]&&identical(z$identity$scenario_order,h$scenario_order)&&!identical(z$plan_id,p$plan_id))
    check(project(z,z$identity$declared_units-1L)$identity$selector$replicate==2L)
    plans[[i]]<-p;srcs[[i]]<-s;total<-total+h$declared_units;streams<-streams+h$declared_streams
    cat('W3E1 PROFILE:',programs[i],h$declared_units,h$declared_streams,'\n')
}
check(total==44000L&&streams==76000L)
check(!anyDuplicated(vapply(plans,function(p)p$plan_id,character(1))))
p<-plans[[3]];s<-srcs[[3]]
check(fn('sl_w3e1_check')(p,s,profile,'wave3','r1'))
a<-select(p,s,c(0L,23999L));check(fn('sl_w3e1_task_check')(a,p,s,profile,'wave3','r1',c(0L,23999L)))
bad<-a;bad[[1]]$identity$streams[[1]]$record$slot<-1L;bad[[1]]$task_id<-hash(bad[[1]]$identity)
err(fn('sl_w3e1_task_check')(bad,p,s,profile,'wave3','r1',c(0L,23999L)))
bad<-p;bad$identity$adapter_registry_id<-'wrong';bad$plan_id<-hash(bad$identity);err(select(bad,s,0L))
bad<-p;bad$native$registry$identity$entries[[2]]$version<-'wrong';err(select(bad,s,0L))
err(select(p,s,c(0L,0L)));err(select(p,s,24000L));err(select(p,s,0))
err(compile(sl_read(file.path(root,'NormalMean.study.siml'))))
err(compile(sl_read(file.path(root,'wave2','CustomMetric.study.siml'))))
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
err(compile(charToRaw(enc2utf8(sub('MASS::rlm','stats::glm',txt,fixed=TRUE)))))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3E1 INHERITED W2G1 PLAN REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w2g1-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3E1 SCOPED NATIVE COMMON PLAN PASS; %d assertions; three prospective profiles, 22 scenarios, 44000 units, 76000 streams, native allocation parity, runtime registry binding, inherited W2G1; no sampling or fitting\n',k))
