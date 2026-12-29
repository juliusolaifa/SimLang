args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
pr<-read.delim(file.path(root,'wave3','PROGRAM_REGISTER.tsv'),colClasses='character',check.names=FALSE)
check(nrow(sr)==9L&&nrow(pr)==3L&&!anyDuplicated(sr$path)&&!anyDuplicated(pr$id))
check(all(sr$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3'))
check(identical(pr$id,c('RP07','RP04','RP02'))&&sum(as.integer(pr$declared_scenarios))==22L&&sum(as.integer(pr$declared_units))==44000L)
block<-function(study,tag){a<-Filter(function(x)x$tag==tag,study$body);check(length(a)==1L);a[[1L]]$body}
cat('W3A EXACT SOURCE AND NATIVE RECOGNITION\n');flush.console()
for(i in seq_len(nrow(pr))){
    r<-pr[i,];ss<-sr[sr$program==r$program,]
    check(identical(ss$kind,c('study','execute','report')))
    raw<-lapply(seq_len(nrow(ss)),function(j){
        s<-sl_read(file.path(root,ss$path[j]));check(identical(digest::digest(s,algo='sha256',serialize=FALSE),ss$sha256[j]));s
    })
    ast<-lapply(raw,sl_parse_source);ds<-sl_parse_source(do.call(c,raw))$tree$declarations
    check(identical(vapply(ds,function(d)d$tag,character(1)),c('study_declaration','execute_declaration','report_declaration')))
    check(identical(lapply(ds,fn('sl_ast_payload')),lapply(unlist(lapply(ast,function(x)x$tree$declarations),recursive=FALSE,use.names=FALSE),fn('sl_ast_payload'))))
    check(all(vapply(ds,function(d)identical(d$name,r$program),logical(1))))
    study<-ds[[1L]];ev<-block(study,'evaluate')
    check(identical(vapply(ev,function(x)x$name,character(1)),strsplit(r$evaluations,';',fixed=TRUE)[[1L]]))
    ms<-Filter(function(x)x$tag=='inline_method',study$body)
    check(identical(vapply(ms,function(x)x$name,character(1)),strsplit(r$methods,';',fixed=TRUE)[[1L]]))
    g<-block(study,'generate');check(sum(vapply(g,function(x)x$tag=='draw',logical(1)))==as.integer(r$draws))
    rp<-block(study,'replication');check(identical(vapply(rp,function(x)x$name,character(1)),c('seed','replicates')))
    check(identical(fn('sl_f_integer')(fn('sl_f_literal')(rp[[2L]]$expression)),2000L))
    design<-Filter(function(x)x$tag=='binding',block(study,'design'))
    counts<-vapply(design,function(x){v<-fn('sl_b_ungroup')(x$expression);if(v$tag=='sequence')length(v$items)else 1L},integer(1))
    check(prod(counts)==as.integer(r$declared_scenarios)&&prod(counts)*2000==as.integer(r$declared_units))
    # Existing Wave2 selector must refuse, not silently choose a scalar path.
    err(fn('sl_w2g1_compile')(raw[[1L]],profile,'wave3','r1'))
    cat('W3A RECOGNITION PASS:',r$id,r$program,r$declared_scenarios,'scenarios;',r$declared_units,'prospective units; W2 compile refused\n');flush.console()
}
# Verify existing implemented sampler inventory, not descriptor registry.
check(identical(names(fn('sl_5c_algorithms')),c('Normal','Bernoulli','PointMass')))
# Inherited Wave 2 remains source-recognized with unchanged prospective behavior.
s<-sl_read(file.path(root,'wave2','FuturePrediction.study.siml'))
p<-fn('sl_w2g1_compile')(s,profile,'wave2','r1')
check(p$identity$declared_units==12000L&&p$identity$declared_streams==24000L&&!p$dispatch_authorized)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3A SCOPED NATIVE SOURCE RECOGNITION PASS; %d assertions; nine exact source blocks, three programs, 22 scenarios and 44000 prospective units; no new elaboration or execution\n',k))
