args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
compile<-function(s)fn('sl_w4d1_compile')(s,profile,'wave4','r1')
project<-fn('sl_w4d1_task_local');hash<-fn('sl_w1e4_hash')
names0<-c('BootstrapMean','PrecisionStudy')
src<-lapply(names0,function(n)sl_read(file.path(root,'wave4',paste0(n,'.study.siml'))))
plans<-lapply(src,compile)
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
cat('W4D1 FIXED NESTED AND ADAPTIVE PROSPECTIVE ROSTERS\n');flush.console()
for(i in 1:2){
    p<-plans[[i]];h<-p$identity;s<-src[[i]];B<-h$roster_per_scenario;mult<-h$streams_per_unit
    check(identical(h$source_sha256,sr$sha256[sr$program==names0[i]&sr$kind=='study'])&&identical(p$plan_id,hash(h)))
    check(length(h$blocks)==6L&&length(h$scenario_order)==6L&&h$declared_units==6L*B&&h$config$capacity==h$declared_units*mult)
    check(!p$registered_state_realized&&!p$scientific_admission&&!p$dispatch_authorized)
    if(i==1L){
        check(h$capability=='nested_bootstrap'&&h$replication$policy=='fixed_outer_nested_inner'&&B==2000L&&mult==2L)
        check(h$declared_minimum==12000L&&h$declared_units==12000L&&h$declared_streams==24000L&&h$declared_inner==11988000L)
        check(h$replication$inner_replicates==999L&&is.null(h$sequence_contract_id))
    }else{
        check(h$capability=='sequential_precision'&&h$replication$policy=='sequential_precision'&&B==100000L&&mult==1L)
        check(h$declared_minimum==6000L&&h$declared_units==600000L&&h$declared_streams==600000L&&is.null(h$declared_inner))
        check(is.null(h$replication$replicates)&&h$replication$minimum==1000L&&h$replication$maximum==100000L&&identical(h$replication$looks,as.list(seq.int(1000L,100000L,1000L))))
        check(identical(h$sequence_contract_id,p$native$sequence$contract_id))
    }
    for(j in 1:6){
        b<-h$blocks[[j]];first<-as.integer((j-1L)*B);last<-as.integer(j*B-1L)
        check(b$first_slot==first&&b$last_slot==last&&b$roster_capacity==B)
        for(k0 in unique(c(first,first+1L,first+998L,first+999L,last))){
            t<-project(p,k0);u<-t$identity;r<-lapply(u$streams,function(z)z$record)
            rep0<-k0-first+1L
            check(identical(t$task_id,hash(u))&&u$selector$replicate==rep0&&identical(u$selector$scenario,b$scenario))
            check(identical(vapply(r,function(z)z$slot,integer(1)),as.integer(k0*mult+seq_len(mult)-1L)))
            check(all(vapply(r,function(z)z$request$address$replicate==rep0&&identical(z$request$address$scenario,b$scenario),logical(1))))
            check(identical(u$target,b$target)&&identical(u$port,b$port)&&!t$state_realized&&!t$dispatch_authorized)
            if(i==1L){
                native<-fn('sl_w4b2_task_local')(p$native,k0)
                check(identical(r,native$identity$streams)&&identical(u$native_generation_task_id,native$task_id))
                check(identical(u$streams[[2]]$shape,list(999L,b$procedure$count))&&r[[2]]$request$budget==999L*b$procedure$count*4L)
                check(is.null(u$monitoring_look))
            }else{
                l<-p$native$generation$identity$laws[[j]]
                a<-fn('sl_5a_address')('wave4',b$scenario,rep0,'data',fn('sl_i3_path')(fn('sl_key_token')(h$study),b$streams[[1]]$component))
                q<-fn('sl_5a_record')(fn('sl_5a_request')(a,l$law$contract,as.integer(2L*l$count)),k0)
                check(identical(r[[1]],q)&&identical(u$monitoring_look,rep0%%1000L==0L)&&identical(u$sequence_contract_id,h$sequence_contract_id))
            }
        }
    }
    select<-function(slots,plan=p)fn('sl_w4d1_select')(plan,s,profile,'wave4','r1',slots)
    slots<-c(h$declared_units-1L,0L,999L);t<-select(slots)
    check(identical(t,lapply(slots,function(k)project(p,k)))&&fn('sl_w4d1_task_check')(t,p,s,profile,'wave4','r1',slots))
    bad<-p;bad$identity$roster_per_scenario<-2L;bad$plan_id<-hash(bad$identity);err(select(0L,bad))
    bad<-t;bad[[1]]$identity$streams[[1]]$record$slot<-0L;bad[[1]]$task_id<-hash(bad[[1]]$identity)
    err(fn('sl_w4d1_task_check')(bad,p,s,profile,'wave4','r1',slots))
    err(select(c(0L,0L)));err(select(h$declared_units));err(select(0))
    txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
    z<-compile(charToRaw(enc2utf8(sub(paste('study',names0[i]),paste('study',paste0('Renamed',i)),txt,fixed=TRUE))))
    check(!identical(z$identity$study,h$study)&&identical(z$identity$replication,h$replication)&&identical(z$identity$capability,h$capability))
    if(i==1L){
        z<-compile(charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE))))
        check(z$identity$declared_units==12L&&z$identity$declared_inner==11988L&&z$identity$replication$inner_replicates==999L)
    }else err(compile(charToRaw(enc2utf8(sub('maximum = 100000','maximum = 24',txt,fixed=TRUE)))))
    cat('W4D1 PROFILE:',names0[i],'minimum',h$declared_minimum,'capacity',h$declared_units,'streams',h$declared_streams,'\n')
}
check(sum(vapply(plans,function(p)p$identity$declared_units,integer(1)))==612000L)
check(sum(vapply(plans,function(p)p$identity$declared_streams,integer(1)))==624000L)
err(compile(sl_read(file.path(root,'NormalMean.study.siml'))))
err(compile(sl_read(file.path(root,'wave3','QuadraticOptimization.study.siml'))))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W4D1 INHERITED COMMON TASK PROJECTION REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w3e1-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0));check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4D1 SCOPED NATIVE COMMON PROSPECTIVE PLAN PASS; %d assertions; two capabilities, 12 scenarios, 18000 minimum and 612000 maximum prospective units, 624000 prospective streams, exact native allocation and original monitoring schedule, inherited W3E1/W2G1; no scientific execution\n',k))
