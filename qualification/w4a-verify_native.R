args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
pr<-read.delim(file.path(root,'wave4','PROGRAM_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(s)digest::digest(s,algo='sha256',serialize=FALSE)
check(nrow(sr)==6L&&nrow(pr)==2L&&!anyDuplicated(sr$path)&&!anyDuplicated(pr$id))
check(all(sr$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3'))
check(identical(pr$id,c('RP06','RP09'))&&sum(as.integer(pr$declared_scenarios))==12L)
check(sum(as.integer(pr$outer_min))==18000L&&sum(as.integer(pr$outer_max))==612000L)
block<-function(study,tag){a<-Filter(function(x)x$tag==tag,study$body);check(length(a)==1L);a[[1L]]$body}
literal<-function(x)fn('sl_f_integer')(fn('sl_f_literal')(x))
cat('W4A EXACT SOURCE AND NATIVE RECOGNITION\n');flush.console()
for(i in 1:2){
    r<-pr[i,];ss<-sr[sr$program==r$program,]
    check(identical(ss$kind,c('study','execute','report')))
    raw<-lapply(seq_len(nrow(ss)),function(j){
        s<-sl_read(file.path(root,ss$path[j]));check(identical(sha(s),ss$sha256[j]));s
    })
    ast<-lapply(raw,sl_parse_source);ds<-sl_parse_source(do.call(c,raw))$tree$declarations
    check(identical(vapply(ds,function(d)d$tag,character(1)),c('study_declaration','execute_declaration','report_declaration')))
    check(identical(lapply(ds,fn('sl_ast_payload')),lapply(unlist(lapply(ast,function(x)x$tree$declarations),recursive=FALSE,use.names=FALSE),fn('sl_ast_payload'))))
    check(all(vapply(ds,function(d)identical(d$name,r$program),logical(1))))
    study<-ds[[1L]];ev<-block(study,'evaluate')
    check(identical(vapply(ev,function(x)x$name,character(1)),strsplit(r$evaluations,';',fixed=TRUE)[[1L]]))
    ms<-Filter(function(x)x$tag=='inline_method',study$body)
    check(identical(vapply(ms,function(x)x$name,character(1)),r$methods))
    g<-block(study,'generate');check(sum(vapply(g,function(x)x$tag=='draw',logical(1)))==1L)
    design<-Filter(function(x)x$tag=='binding',block(study,'design'))
    counts<-vapply(design,function(x){v<-fn('sl_b_ungroup')(x$expression);if(v$tag=='sequence')length(v$items)else 1L},integer(1))
    check(prod(counts)==6L)
    rp<-block(study,'replication');check(literal(rp[[1]]$expression)==2026L)
    if(i==1L){
        check(identical(vapply(rp,function(x)x$name,character(1)),c('seed','replicates'))&&literal(rp[[2]]$expression)==2000L)
        out<-Filter(function(a)a$tag=='output',ms[[1]]$body);check(length(out)==1L)
        call<-fn('sl_b_ungroup')(out[[1]]$expression)
        check(call$tag=='call'&&call$callee$name=='bootstrap_interval'&&length(call$arguments)==4L)
        args0<-call$arguments
        check(identical(args0[[3]]$name,'replicates')&&literal(args0[[3]]$expression)==999L)
        check(identical(args0[[2]]$name,'estimator')&&args0[[2]]$expression$name=='mean')
        check(6L*2000L*999L==11988000L)
    }else{
        check(length(rp)==6L&&identical(vapply(rp[1:5],function(x)x$name,character(1)),c('seed','minimum','maximum','monitor','scope')))
        check(literal(rp[[2]]$expression)==1000L&&literal(rp[[3]]$expression)==100000L)
        m<-fn('sl_b_ungroup')(rp[[4]]$expression)
        check(m$tag=='call'&&m$callee$name=='every'&&literal(m$arguments[[1]]$expression)==1000L)
        check(rp[[5]]$expression$name=='per_scenario'&&rp[[6]]$tag=='until')
        check(length(seq.int(1000L,100000L,by=1000L))==100L)
    }
    err(fn('sl_w2g1_compile')(raw[[1]],profile,'wave4','r1'))
    err(fn('sl_w3e1_compile')(raw[[1]],profile,'wave4','r1'))
    cat('W4A RECOGNITION PASS:',r$id,r$program,'six scenarios; original replication contract retained\n')
}
s<-sl_read(file.path(root,'wave3','QuadraticOptimization.study.siml'))
p<-fn('sl_w3e1_compile')(s,profile,'wave3','r1')
check(p$identity$declared_units==12000L&&p$identity$declared_streams==12000L&&!p$dispatch_authorized)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4A SCOPED NATIVE SOURCE RECOGNITION PASS; %d assertions; six original source blocks, two programs, twelve scenarios, 18000 to 612000 prospective outer units; no sampling or stopping execution\n',k))
