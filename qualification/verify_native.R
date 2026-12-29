args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
hash<-fn('sl_w1e4_hash');sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
compile<-function(s)fn('sl_w4d1_compile')(s,profile,'wave4','r1')
request<-fn('sl_w4d4_request');snapshot<-fn('sl_w4d4_snapshot');report<-fn('sl_w4d4_table')
start<-fn('sl_w4d3_start');run<-fn('sl_w4d3_run');restore<-fn('sl_w4d3_restore');audit<-fn('sl_w4d3_audit')
decode<-fn('sl_a4_unhex');project<-fn('sl_w4d1_task_local')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-10,check.attributes=FALSE))
reg<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
programs<-c('BootstrapMean','PrecisionStudy');stores<-c('results/06-bootstrap','results/09-precision')
grid<-expand.grid(mu=c(0,1),n=c(20L,50L,100L),KEEP.OUT.ATTRS=FALSE)
check(nrow(reg)==6L&&all(reg$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3'))
for(j in seq_len(nrow(reg)))check(identical(sha(sl_read(file.path(root,reg$path[j]))),reg$sha256[j]))
# Independent stream traversal and numerical references: never use candidate observations.
reference<-function(nested){
    prior<-seed();kind<-RNGkind()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);state<-get('.Random.seed',.GlobalEnv)
    out<-list()
    for(i in 1:6){
        n<-grid$n[i];mu<-grid$mu[i]
        for(j in 1:2){
            assign('.Random.seed',state,.GlobalEnv);u<-runif(2L*n)
            x<-mu+2*sqrt(-2*log(u[seq.int(1L,2L*n,2L)]))*cos(2*pi*u[seq.int(2L,2L*n,2L)])
            state<-parallel::nextRNGStream(state);idx<-NULL
            if(nested){
                assign('.Random.seed',state,.GlobalEnv)
                a<-matrix(round(runif(999L*n*4L)*4294967088),ncol=4L,byrow=TRUE)
                cut<-floor(4294967087/n)*n;ok<-rowSums(a<=cut)>0L
                if(!all(ok))stop('independent reference exhausted reserved index block')
                j0<-max.col(a<=cut,ties.method='first')
                idx<-as.integer(1+(a[cbind(seq_len(nrow(a)),j0)]-1)%%n)
                m<-apply(matrix(idx,nrow=999L,byrow=TRUE),1,function(v)mean(x[v]))
                ep<-as.double(stats::quantile(m,c(.025,.975),type=1,names=FALSE))
                state<-parallel::nextRNGStream(state)
            }else ep<-mean(x)+c(-1,1)*qt(.975,n-1L)*sd(x)/sqrt(n)
            out[[length(out)+1L]]<-list(endpoints=ep,membership=as.integer(ep[1]<=mu&&mu<=ep[2]),mu=mu,n=n,indices=idx)
        }
        if(!nested&&i<6L)for(k0 in seq_len(99998L))state<-parallel::nextRNGStream(state)
    }
    out
}
cat('W4E SIX ORIGINAL SOURCE BLOCKS AND PROSPECTIVE ROSTERS\n');flush.console()
srcs<-list();total_min<-total_max<-total_streams<-0L
for(i in 1:2){
    getsrc<-function(kind)sl_read(file.path(root,'wave4',paste0(programs[i],'.',kind,'.siml')))
    s<-getsrc('study');ex<-getsrc('execute');rs<-getsrc('report')
    ast<-sl_parse_source(c(s,charToRaw('\n'),ex,charToRaw('\n'),rs))
    tags<-vapply(ast$tree$declarations,function(d)d$tag,character(1))
    check(identical(tags,c('study_declaration','execute_declaration','report_declaration')))
    p<-compile(s);h<-p$identity
    check(length(h$scenario_order)==6L&&identical(h$source_sha256,sha(s))&&!p$dispatch_authorized&&!p$scientific_admission)
    check(h$declared_minimum==c(12000L,6000L)[i]&&h$declared_units==c(12000L,600000L)[i]&&h$declared_streams==c(24000L,600000L)[i])
    if(i==1L)check(h$declared_inner==11988000L&&h$replication$inner_replicates==999L)
    else check(identical(h$replication$looks,as.list(seq.int(1000L,100000L,1000L)))&&h$replication$width_goal_ticks==100L&&is.null(h$replication$replicates))
    r<-request(ex,rs,s,profile,p,stores[i],'snapshot-001')
    check(identical(r$keys,h$evaluations)&&identical(r$report_sha256,sha(rs))&&identical(r$execute_sha256,sha(ex)))
    t<-project(p,h$declared_units-1L)
    check(t$identity$selector$replicate==h$roster_per_scenario&&tail(t$identity$streams,1)[[1]]$record$slot==h$declared_streams-1L)
    total_min<-total_min+h$declared_minimum;total_max<-total_max+h$declared_units;total_streams<-total_streams+h$declared_streams
    srcs[[i]]<-list(study=s,execute=ex,report=rs)
}
check(total_min==18000L&&total_max==612000L&&total_streams==624000L)
cat('W4E PROSPECTIVE:',total_min,'minimum;',total_max,'capacity;',total_streams,'streams; 11988000 prospective inner resamples\n');flush.console()
cat('W4E END-TO-END FIXED AND ADAPTIVE PREFIX INTEGRATION\n');flush.console()
recorded<-nstreams<-inner<-nsc<-nref<-0L
for(i in 1:2){
    nested<-i==1L;src<-srcs[[i]]
    txt<-rawToChar(src$study);Encoding(txt)<-'UTF-8'
    s<-if(nested)charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))else src$study
    p<-compile(s);h<-p$identity;B<-h$roster_per_scenario
    path<-tempfile('w4e-');invisible(start(path,p,s,profile,'wave4','r1'))
    ref<-reference(nested);check(length(ref)==12L&&identical(before,seed())&&identical(kind,RNGkind()))
    snap<-function()snapshot(path,p,s,profile,'wave4','r1')
    empty<-snap();check(empty$recorded==0L)
    if(nested){
        z<-run(path,p,s,profile,'wave4','r1',1:0)
        mid<-snap();check(mid$recorded==2L&&mid$status=='RosterIncomplete')
        z<-run(path,p,s,profile,'wave4','r1',2:11)
    }else{
        for(j in 1:6){
            first<-as.integer((j-1L)*B)
            z<-run(path,p,s,profile,'wave4','r1',c(first,first+1L))
            check(all(z$status[c(first+1L,first+2L)]=='Recorded'))
            if(j==1L){mid<-snap();check(mid$recorded==2L&&mid$status=='AdaptiveInProgress')}
        }
    }
    out<-snap()
    check(out$recorded==12L&&out$attempts==12L&&z$sequence==24L&&identical(out$identity$ledger_tip,z$tip))
    check(out$status==if(nested)'RosterRecorded'else'AdaptiveInProgress')
    check(identical(out$snapshot_id,hash(out$identity))&&identical(out$identity$rows_sha256,hash(out$rows)))
    check(identical(mid$rows[[1L]],out$rows[[1L]])&&!out$scientific_mcse_authorized&&!out$scientific_admission)
    tbl<-report(path,p,s,profile,'wave4','r1',src$execute,src$report,stores[i],'snapshot-001')
    check(identical(tbl$identity$snapshot_id,out$snapshot_id)&&identical(tbl$report_id,hash(tbl$identity))&&identical(tbl$identity$rows_sha256,hash(tbl$rows)))
    check(identical(tbl$identity$summary_sha256,hash(tbl$precision_summary))&&!tbl$dispatch_authorized)
    for(j in 1:6){
        row<-out$rows[[j]];a<-row$performance
        ix<-as.integer((j-1L)*B+c(1L,2L));rr<-ref[(2L*j-1L):(2L*j)]
        check(row$progress$recorded==2L&&row$attempts==2L&&row$ledger_counts$Recorded==2L)
        for(l in 1:2){
            q<-z$terminal[[ix[l]]];e<-q$record$evidence;v<-rr[[l]]
            check(identical(q$sha256,hash(q$record))&&q$record$slot==ix[l]-1L&&q$record$unit$replicate==l)
            check(identical(row$receipt_inventory[[l]],list(slot=ix[l]-1L,sha256=q$sha256)))
            check(close(c(decode(e$lower_bits),decode(e$upper_bits)),v$endpoints)&&decode(e$truth_bits)==v$mu)
            check(e$membership==v$membership&&identical(e$state,if(v$membership==1L)'Covered'else'Uncovered'))
            check(length(q$record$streams)==if(nested)2L else 1L)
            if(nested){
                check(identical(e$inner$indices_sha256,hash(v$indices))&&e$inner$completed_means==999L&&e$inner$primitive_steps==999L*v$n*4L)
                inner<-inner+e$inner$completed_means
            }
            nstreams<-nstreams+length(q$record$streams)
        }
        v<-vapply(rr,function(r)r$membership,integer(1));K<-sum(v)
        if(nested){
            check(a$results$R$value==mean(v)&&a$results$R$denominator==2L&&a$results$F$value==0&&a$results$F$denominator==2L)
            check(a$results$U$status=='NumericalMCSEAvailable'&&close(a$results$U$value,sd(v)/sqrt(2))&&a$results$U$denominator==2L&&!a$results$U$uncertainty_admitted)
            nref<-nref+3L
        }else{
            m<-a$precision;sm<-tbl$precision_summary[[j]]
            check(m$recorded==2L&&m$resolved_prefix==2L&&m$covered==K&&m$status=='AwaitingLook'&&m$next_look==1000L)
            check(is.null(m$last_qualified_look)&&!m$current_prefix_has_look&&length(m$look_history)==0L)
            check(sm$recorded==2L&&sm$status=='AwaitingLook'&&sm$next_look==1000L&&is.null(sm$last_qualified_look))
            check(all(vapply(a$results,function(x)x$status=='Withheld'&&is.null(x$value)&&is.null(x$denominator),logical(1))))
            nref<-nref+2L
        }
        for(l in seq_along(a$results)){
            r<-a$results[[l]];cell<-tbl$rows[[j]]$cells[[l]]
            check(identical(cell,list(status=r$status,value=r$value,reason=r$reason,denominator=r$denominator)))
        }
        cat('W4E SCENARIO:',programs[i],grid$n[j],grid$mu[j],'recorded 2; covered',K,'\n');flush.console()
    }
    err(run(path,p,s,profile,'wave4','r1',0L))
    check(audit(path,p,s,profile,'wave4','r1',0L))
    check(identical(z,restore(path,p,s,profile,'wave4','r1'))&&identical(before,seed())&&identical(kind,RNGkind()))
    recorded<-recorded+12L;nsc<-nsc+6L
    cat('W4E PROFILE:',programs[i],'12 actual outer units; 6 scenarios; source-bound persistent reporting and selected replay\n');flush.console()
    unlink(path,recursive=TRUE)
}
check(recorded==24L&&nstreams==36L&&inner==11988L&&nsc==12L&&nref==30L)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4E SCOPED NATIVE WAVE 4 INTEGRATION PASS; %d assertions; 24 actual outer units, 12 scenarios, 36 streams, 11988 actual inner resamples, 30 evaluation/disposition references; original 18000 minimum/612000 maximum prospective units and 624000 streams; six source blocks; adaptive first look and production scale remain unqualified\n',k))
