args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
sr<-read.delim(file.path(root,'wave5','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
pr<-read.delim(file.path(root,'wave5','PROGRAM_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(nrow(sr)==6L&&nrow(pr)==2L&&!anyDuplicated(sr$path)&&!anyDuplicated(pr$id))
check(all(sr$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3')&&identical(pr$id,c('RP10','RP11')))
check(sum(as.integer(pr$outer_max))==13000L&&sum(as.integer(pr$declared_scenarios))==5L)
block<-function(study,tag){a<-Filter(function(x)x$tag==tag,study$body);check(length(a)==1L);a[[1L]]$body}
literal<-function(x)fn('sl_f_integer')(fn('sl_f_literal')(x))
ungroup<-fn('sl_b_ungroup');payload<-fn('sl_ast_payload')
studies<-list();methods<-list()
cat('W5A EXACT SOURCE AND NATIVE RECOGNITION\n');flush.console()
for(i in 1:2){
    r<-pr[i,];ss<-sr[sr$program==r$program,]
    check(identical(ss$kind,c('study','execute','report')))
    raw<-lapply(seq_len(nrow(ss)),function(j){s<-sl_read(file.path(root,ss$path[j]));check(identical(sha(s),ss$sha256[j]));s})
    ast<-lapply(raw,sl_parse_source);ds<-sl_parse_source(do.call(c,raw))$tree$declarations
    check(identical(vapply(ds,function(d)d$tag,character(1)),c('study_declaration','execute_declaration','report_declaration')))
    check(identical(lapply(ds,payload),lapply(unlist(lapply(ast,function(x)x$tree$declarations),recursive=FALSE,use.names=FALSE),payload)))
    check(all(vapply(ds,function(d)identical(d$name,r$program),logical(1))))
    study<-ds[[1L]];studies[[i]]<-study
    ev<-block(study,'evaluate')
    check(identical(vapply(ev,function(x)x$name,character(1)),strsplit(r$evaluations,';',fixed=TRUE)[[1L]]))
    ms<-Filter(function(x)x$tag=='inline_method',study$body);methods[[i]]<-ms
    check(identical(vapply(ms,function(x)x$name,character(1)),strsplit(r$methods,';',fixed=TRUE)[[1L]]))
    design<-Filter(function(x)x$tag=='binding',block(study,'design'))
    counts<-vapply(design,function(x){v<-ungroup(x$expression);if(v$tag=='sequence')length(v$items)else 1L},integer(1))
    check(prod(counts)==as.integer(r$declared_scenarios))
    n<-ungroup(design[[1L]]$expression);check(identical(vapply(n$items,literal,integer(1)),if(i==1L)c(20L,50L)else c(20L,50L,100L)))
    rp<-block(study,'replication')
    check(identical(vapply(rp,function(x)x$name,character(1)),c('seed','replicates'))&&literal(rp[[1L]]$expression)==2026L)
    check(literal(rp[[2L]]$expression)==c(2000L,3000L)[i]&&prod(counts)*literal(rp[[2L]]$expression)==as.integer(r$outer_max))
    ex<-ds[[2L]]$body
    check(identical(vapply(ex,function(x)x$name,character(1)),if(i==1L)c('store','checkpoint','retain')else c('store','backend','workers','reuse_from')))
    check(identical(ungroup(ex[[1L]]$expression)$value,c('results/10-extension-base','results/10-extension-next')[i]))
    if(i==1L){
        v<-ungroup(ex[[2L]]$expression);check(v$tag=='call'&&v$callee$name=='every'&&literal(v$arguments[[1L]]$expression)==100L)
        check(v$arguments[[2L]]$name=='unit'&&v$arguments[[2L]]$expression$name=='replicates'&&ex[[3L]]$expression$name=='replicate_results')
    }else{
        check(ex[[2L]]$expression$name=='parallel'&&literal(ex[[3L]]$expression)==8L)
        check(identical(ungroup(ex[[4L]]$expression)$value,'results/10-extension-base'))
    }
    rr<-ds[[3L]]$body
    check(length(rr)==3L&&identical(ungroup(rr[[2L]]$expression)$value,'snapshot-001'))
    t<-ungroup(rr[[3L]]$expression)
    check(t$tag=='call'&&t$callee$name=='table'&&identical(vapply(t$arguments,function(x)x$expression$name,character(1)),strsplit(r$evaluations,';',fixed=TRUE)[[1L]]))
    err(fn('sl_w4d1_compile')(raw[[1L]],profile,'wave5','r1'))
    cat('W5A RECOGNITION:',r$id,r$program,'scenarios',prod(counts),'prospective outer',r$outer_max,'\n')
}
# Structural compatibility candidates only; no cross-revision evidence admission.
check(identical(payload(methods[[1L]][[1L]]),payload(methods[[2L]][[1L]])))
for(tag in c('generate','targets'))check(identical(lapply(block(studies[[1L]],tag),payload),lapply(block(studies[[2L]],tag),payload)))
check(!identical(payload(methods[[2L]][[1L]]),payload(methods[[2L]][[2L]])))
# Conditional workload arithmetic and slot-shift counterexample.
oldN<-2L*2000L;newN<-3L*3000L
check(oldN==4000L&&newN==9000L&&newN-oldN==5000L&&2L*newN-oldN==14000L)
check(2000L!=3000L) # n=50 first naive scenario-major slot changes: same seed is insufficient.
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W5A SCOPED NATIVE SOURCE RECOGNITION PASS; %d assertions; six original blocks, five scenarios, 13000 prospective outer units; conditional 4000 reuse candidates, 5000 new data and 14000 new methods; no reuse admission, dispatch or execution\n',k))
