args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang')); profile<-fn('sl_installed_profile')()
source<-sl_read(file.path(root,'NormalMean.study.siml'))
key<-function(kind,id,rev='r1')fn('sl_key')(kind,fn('sl_i3_path')('wave1','NormalMean',id),rev)
tab<-read.delim(file.path(root,'PROCEDURE_METADATA.tsv'),colClasses='character',check.names=FALSE)
stopifnot(nrow(tab)==2L,all(tab$namespace=='wave1'),all(tab$revision=='r1'),all(tab$study=='NormalMean'),length(unique(tab$source_sha256))==1L)
metadata<-list(schema='SimLang-W1D1-metadata-v0.1',source_sha256=tab$source_sha256[1],study=key('study','study'),entries=lapply(seq_len(nrow(tab)),function(i)list(port=list(producer=key('method',tab$method[i]),output=tab$output[i]),target=key('target',tab$target[i]),level=tab$level[i],representation=tab$representation[i],basis=tab$basis[i])))
f<-fn('sl_w1d1_contracts'); verify<-fn('sl_w1d1_check')
check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L};k<-0L
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before <- seed()
text <- rawToChar(source); Encoding(text)<-'UTF-8'
# Separate declared reduced study, not a subset silently used as complete.
base <- sub('[20, 50, 100]','20',text,fixed=TRUE)
base <- sub('[0, 1]','0',base,fixed=TRUE)
proc <- fn('sl_w1f1_procedure'); contract <- fn('sl_w1f1_contracts'); audit <- fn('sl_w1f1_check')
checkerr <- function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
k0 <- proc()
check(identical(k0$id,'fixed_iid_paired_coverage_v1'))
check(identical(k0$minimum_replications,2L)&&!k0$fallback&&!k0$ideal_law_exactness)
check(identical(k0$sample_covariance_denominator,'B-1')&&identical(k0$mean_variance_denominator,'B'))
check(identical(k0$independence,'model_assumption_not_proved_by_pseudorandom_streams'))
checkerr(proc('fixed_iid_normal_mean_delta_v1'));checkerr(proc('bootstrap'));checkerr(proc(NULL))
cat('W2A SOURCE AUTHORITY AND RECOGNITION\n');flush.console()
sr<-read.delim(file.path(root,'wave2','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
pr<-read.delim(file.path(root,'wave2','PROGRAM_REGISTER.tsv'),colClasses='character',check.names=FALSE)
check(nrow(sr)==15L&&nrow(pr)==5L&&!anyDuplicated(sr$path)&&!anyDuplicated(pr$id))
check(all(sr$book_commit=='01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3'))
check(identical(pr$program,c('MeanTests','FuturePrediction','ComposedMean','CustomMetric','FailureAware')))
check(all(pr$declared_scenarios=='6'&pr$declared_units=='12000'))
read_module<-function(row){
    s<-sl_read(file.path(root,row$path))
    check(identical(digest::digest(s,algo='sha256',serialize=FALSE),row$sha256))
    s
}
block<-function(study,tag) {
    x<-Filter(function(x)identical(x$tag,tag),study$body)
    check(length(x)==1L);x[[1L]]$body
}
for(i in seq_len(nrow(pr))){
    r<-pr[i,];ss<-sr[sr$program==r$program,]
    check(identical(ss$kind,c('study','execute','report')))
    raw<-lapply(seq_len(nrow(ss)),function(j)read_module(ss[j,]))
    ast<-lapply(raw,sl_parse_source)
    combined<-sl_parse_source(do.call(c,raw))
    ds<-combined$tree$declarations
    expected<-c(if(r$program=='CustomMetric')'metric_declaration','study_declaration','execute_declaration','report_declaration')
    check(identical(vapply(ds,function(d)d$tag,character(1)),expected))
    check(identical(lapply(ds,fn('sl_ast_payload')),lapply(unlist(lapply(ast,function(x)x$tree$declarations),recursive=FALSE,use.names=FALSE),fn('sl_ast_payload'))))
    study<-Filter(function(x)x$tag=='study_declaration',ds)[[1L]]
    check(identical(study$name,r$program))
    check(all(vapply(tail(ds,2L),function(d)identical(d$name,r$program),logical(1))))
    ev<-block(study,'evaluate')
    check(identical(vapply(ev,function(x)x$name,character(1)),strsplit(r$evaluations,';',fixed=TRUE)[[1L]]))
    ms<-Filter(function(x)x$tag=='inline_method',study$body)
    check(identical(vapply(ms,function(x)x$name,character(1)),strsplit(r$methods,';',fixed=TRUE)[[1L]]))
    g<-block(study,'generate')
    check(sum(vapply(g,function(x)x$tag=='draw',logical(1)))==as.integer(r$draws))
    check(sum(vapply(study$body,function(x)x$tag=='operation',logical(1)))==as.integer(r$operations))
    rp<-block(study,'replication')
    check(identical(vapply(rp,function(x)x$name,character(1)),c('seed','replicates')))
    check(identical(fn('sl_f_integer')(fn('sl_f_literal')(rp[[2L]]$expression)),2000L))
    design<-Filter(function(x)x$tag=='binding',block(study,'design'))
    counts<-vapply(design,function(x){v<-fn('sl_b_ungroup')(x$expression);if(v$tag=='sequence')length(v$items)else 1L},integer(1))
    check(prod(counts)==6)
    # Current W1 must reject rather than silently reinterpret these programs.
    e<-tryCatch(fn('sl_w1b_structure')(raw[[1L]],profile,'wave2','r1'),error=function(e)e)
    check(inherits(e,'simlang_w1b_error')&&identical(e$code,r$w1_structural_refusal))
    cat('W2A RECOGNITION PASS:',r$id,r$program,'; 6 scenarios, 12000 prospective units; W1 refusal',e$code,'\n')
    flush.console()
}
# Inherited W1 remains structurally recognized, not dispatched.
w1<-fn('sl_w1b_structure')(source,profile,'wave1','r1')
check(identical(w1$status,'structural_candidate')&&!w1$runnable&&!w1$dispatch_authorized)
check(identical(names(w1$evaluations),c('R','C₁','C₂','Δ','U')))
check(identical(before,seed()))
cat('W2A SCOPED NATIVE SOURCE RECOGNITION PASS;',k,'assertions; 15 exact source blocks, five programs; no new elaboration or execution\n')
