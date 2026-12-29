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
run<-function(p,s,slots)fn('sl_w3e2_execute')(p,s,profile,'wave3','r1',slots)
verify<-function(q,p,s,slots)fn('sl_w3e2_check')(q,p,s,profile,'wave3','r1',slots)
ctx<-fn('sl_w3e2_context_local');native<-fn('sl_w3e2_native_local')
size<-function(x)length(serialize(x,NULL,version=3))
decode<-fn('sl_w2g2_bits_local')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-11,check.attributes=FALSE))
total<-0L;total_native<-0;total_compact<-0
cat('W3E2 NATIVE COMPACT EVIDENCE PARITY\n');flush.console()
for(i in 1:3){
    source<-sl_read(file.path(root,'wave3',paste0(programs[i],'.study.siml')))
    check(identical(sha(source),reg$sha256[reg$program==programs[i]&reg$kind=='study']))
    txt<-rawToChar(source);Encoding(txt)<-'UTF-8'
    s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
    p<-compile(s);h<-p$identity;static<-ctx(p,s,profile,'wave3','r1')
    slots<-as.integer(c(h$declared_units-1L,0L,1L,2L))
    a<-run(p,s,slots)
    for(j in seq_along(slots)){
        k0<-slots[j];q<-native(p,static,profile,k0);r<-q$receipt;c0<-a[[j]]$record;t<-project(p,k0)
        check(identical(a[[j]]$sha256,hash(c0))&&identical(c0$plan_id,p$plan_id)&&identical(c0$task_id,t$task_id))
        check(identical(c0$native_receipt_sha256,q$receipt_sha256)&&identical(c0$unit,r$unit)&&identical(c0$slot,k0)&&identical(c0$status,r$status))
        check(!c0$ideal_law_exactness&&!c0$scientific_admission&&!c0$dispatch_authorized&&c0$capability==caps[i])
        check(length(c0$streams)==multiplicity[i]&&size(a[[j]])<size(q))
        samples<-if(i==1L)list(r$sample)else list(r$generation$receipt$design,r$generation$receipt$error)
        for(l in seq_along(samples)){
            st<-c0$streams[[l]];nt<-t$identity$streams[[l]]
            check(identical(st$sample_sha256,hash(samples[[l]]))&&identical(st$slot,nt$record$slot)&&identical(st$shape,nt$shape))
            check(st$primitive_steps==nt$record$request$budget&&identical(st$algorithm,nt$algorithm)&&identical(st$visibility,nt$visibility))
        }
        e<-c0$evidence
        if(i==1L){
            check(e$kind=='quadratic_squared_error'&&identical(e$estimate_bits,r$estimate_bits)&&identical(e$squared_error_bits,r$squared_error_bits))
            check(e$status=='Available'&&e$minimizer$cardinality==1L&&identical(e$minimizer$proof_sha256,r$estimate$result$record$minimizer_sha256))
            check(close(decode(e$squared_error_bits),(decode(e$estimate_bits)-decode(e$truth_bits))^2))
        }else if(i==2L){
            check(e$kind=='support_loss'&&identical(e$loss,r$loss)&&identical(e$selection,r$screening$record$method$selection))
            sc<-static$scenarios[[k0%/%2L+1L]]
            check(e$status=='Available'&&e$loss==sum(xor(seq_len(sc$p)%in%unlist(e$estimate_indices),seq_len(sc$p)%in%unlist(e$truth_indices))))
            check(identical(e$observation_sha256,r$custody$observations_sha256))
        }else{
            check(e$kind=='paired_regression_loss'&&identical(e$registry_id,p$native$registry$registry_id)&&identical(e$failure_state,r$contribution$failure_state))
            check(identical(e$observation_sha256,r$custody$observation_sha256))
            for(l in 1:2){
                v<-r$contribution$contributions[[l]];w<-e$methods[[l]]
                check(identical(w$port,v$port)&&identical(w$method_status,v$method_status)&&identical(w$squared_error_bits,v$squared_error_bits))
                if(w$status=='Available')check(close(decode(w$squared_error_bits),(decode(w$estimate_bits)-decode(e$truth_bits))^2))
            }
            check(identical(e$left_bits,e$methods[[1L]]$squared_error_bits)&&identical(e$right_bits,e$methods[[2L]]$squared_error_bits))
        }
        total<-total+1L;total_native<-total_native+size(q);total_compact<-total_compact+size(a[[j]])
        cat('W3E2 UNIT:',programs[i],k0,'native bytes',size(q),'compact bytes',size(a[[j]]),'\n')
    }
    check(identical(run(p,s,rev(slots[1:2])),rev(a[1:2])))
    check(verify(a[2],p,s,0L))
    bad<-a[2];bad[[1]]$record$streams[[1]]$primitive_steps<-1L;bad[[1]]$sha256<-hash(bad[[1]]$record)
    err(verify(bad,p,s,0L))
    bad<-a[2];bad[[1]]$record$evidence$target_sha256<-'wrong';bad[[1]]$sha256<-hash(bad[[1]]$record);err(verify(bad,p,s,0L))
    err(run(p,s,c(0L,0L)));err(run(p,s,h$declared_units));err(run(p,s,0))
}
check(total==12L&&total_compact<total_native)
cat('W3E2 REPRESENTATION TOTAL:',total_native,'native bytes',total_compact,'compact bytes\n')
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3E2 INHERITED W2G2 COMPACT STREAM REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w2g2-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3E2 SCOPED NATIVE COMPACT TASK PASS; %d assertions; 12 reduced actual units, three profiles, native evidence parity, compact serialization sizes, strict replay and inherited W2G2; no durable ledger or production campaign\n',k))
