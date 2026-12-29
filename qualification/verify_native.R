args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
compile<-function(s)fn('sl_w4d1_compile')(s,profile,'wave4','r1')
hash<-fn('sl_w1e4_hash');bytes<-function(x)length(serialize(x,NULL,version=3L))
validate<-fn('sl_w4d2_validate_local');compact<-fn('sl_w4d2_compact_local');task<-fn('sl_w4d1_task_local');native<-fn('sl_w4d2_native_local')
total_native<-total_compact<-0
cat('W4D2 COMPACT LOCAL RECEIPTS AND INDEPENDENT OPERAND REFERENCES\n');flush.console()
for(i in 1:2){
    s<-sl_read(file.path(root,'wave4',paste0(c('BootstrapMean','PrecisionStudy')[i],'.study.siml')))
    if(i==1L){txt<-rawToChar(s);Encoding(txt)<-'UTF-8';s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))}
    p<-compile(s);h<-p$identity;ctx<-fn('sl_w4d2_context_local')(p,s,profile,'wave4','r1')
    slots<-as.integer(c(0,2*h$roster_per_scenario,4*h$roster_per_scenario))
    rr<-list();full_bytes<-small_bytes<-0
    for(k0 in slots){
        q<-native(p,ctx,profile,k0);t<-task(p,k0);a<-compact(p,ctx,t,q);rr[[length(rr)+1L]]<-a
        z<-a$record;e<-z$evidence
        check(validate(a,p,k0,ctx)&&identical(z$native_receipt_sha256,hash(q))&&identical(a$sha256,hash(z)))
        check(z$slot==k0&&identical(z$task_id,t$task_id)&&!z$scientific_admission&&!z$dispatch_authorized)
        check(e$state %in% c('Covered','Uncovered')&&e$membership %in% 0:1)
        sc<-ctx$scenarios[[k0%/%h$roster_per_scenario+1L]]
        check(identical(e$target_sha256,hash(sc$truth$identity))&&identical(e$role_sha256,hash(sc$role)))
        if(i==1L){
            r<-q$contribution;g<-q$generation$receipt
            check(identical(e$lower_bits,r$interval$lower_bits)&&identical(e$upper_bits,r$interval$upper_bits)&&identical(e$truth_bits,r$reference$bits))
            check(identical(e$membership,r$membership)&&identical(e$inner$indices_sha256,hash(g$resampling$indices))&&identical(e$inner$means_sha256,hash(r$interval$inner$means)))
            check(e$inner$completed_means==999L&&e$inner$declared_means==999L&&e$inner$primitive_steps==999L*sc$count*4L)
            check(length(z$streams)==2L&&!any(c('indices','means') %in% names(e$inner))&&is.null(e$inner[['indices',exact=TRUE]])&&is.null(e$inner[['means',exact=TRUE]]))
        }else{
            r<-q$receipt;ep<-r$method$interval$outcome$payload
            check(identical(e$lower_bits,ep$lower_bits)&&identical(e$upper_bits,ep$upper_bits)&&identical(e$truth_bits,r$reference$outcome$payload$items[[1L]]$bits))
            check(identical(e$membership,r$membership$membership)&&identical(e$method_sha256,hash(r$method))&&is.null(e$inner)&&length(z$streams)==1L)
        }
        check(identical(e$membership,fn('sl_w1d3_membership')(e$lower_bits,e$upper_bits,e$truth_bits)))
        check(bytes(a)<bytes(q)&&bytes(a)<65536L)
        full_bytes<-full_bytes+bytes(q);small_bytes<-small_bytes+bytes(a)
        bad<-a;bad$record$evidence$membership<-1L-e$membership;bad$sha256<-hash(bad$record);err(validate(bad,p,k0,ctx))
        bad<-a;bad$record$evidence$truth_bits<-fn('sl_a4_hex')(123.0);bad$sha256<-hash(bad$record);err(validate(bad,p,k0,ctx))
        bad<-a;bad$record$streams[[1L]]$primitive_steps<-0L;bad$sha256<-hash(bad$record);err(validate(bad,p,k0,ctx))
        if(i==1L){bad<-a;bad$record$evidence$inner$completed_means<-998L;bad$sha256<-hash(bad$record);err(validate(bad,p,k0,ctx))}
    }
    check(fn('sl_w4d2_check')(rr[1],p,s,profile,'wave4','r1',slots[1]))
    err(validate(rr[[1]],p,slots[2],ctx))
    err(fn('sl_w4d2_execute')(p,s,profile,'wave4','r1',c(0L,0L)))
    err(fn('sl_w4d2_execute')(p,s,profile,'wave4','r1',h$declared_units))
    total_native<-total_native+full_bytes;total_compact<-total_compact+small_bytes
    cat('W4D2 PROFILE:',h$capability,'units',length(slots),'native serialized bytes',full_bytes,'compact serialized bytes',small_bytes,'\n');flush.console()
}
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W4D2 TOTAL BYTES:',total_native,total_compact,'\n')
cat(sprintf('W4D2 SCOPED NATIVE COMPACT RECEIPT PASS; %d assertions; six actual units, three per capability, exact retained operands and fingerprints, structural mutations and selected scientific replay; no persistence or adaptive dispatch\n',k))
