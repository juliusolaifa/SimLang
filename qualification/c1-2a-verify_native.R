args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.2A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s));collect<-function(s,ns="c12a",rev="r1")fn("sl_c12a_collect")(if(is.raw(s))s else raw(s),profile,ns,rev)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-1-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
z<-sl_read(file.path(root,"c1-1","book-13-source.qmd"));lines<-strsplit(rawToChar(z),"\n",fixed=TRUE)[[1L]]
fence<-paste0(strrep(intToUtf8(96L),3L),"simlang")
beg<-which(lines==fence);blocks<-lapply(beg,function(i){j<-which(seq_along(lines)>i&lines==strrep(intToUtf8(96L),3L))[1L];paste0(paste(lines[seq.int(i+1L,j-1L)],collapse="\n"),"\n")})
study_names<-c("NormalMean","RegressionComparison","MeanTests","SupportRecovery","FuturePrediction","BootstrapMean","QuadraticOptimization","FailureAware","PrecisionStudy","ExtensionBase","ExtensionNext","ComposedMean","CustomMetric")
# Independently read procedure and target names from each original source block.
for(i in seq_along(study_names)){
    src<-paste(blocks[((i-1L)*3L+1L):(i*3L)],collapse="\n")
    q<-collect(src,rev=paste0("r",i));r<-q$roots[[1L]];reg<-q$index$registry
    check(length(q$roots)==1L&&length(q$index$requests)==2L)
    check(identical(names(r$B),c("A","D","G","T","M","E","R")))
    check(identical(fn("sl_reg_get")(reg,r$study)$payload$name,study_names[i]))
    check(all(vapply(r$B[c("D","G","R")],length,integer(1))==1L))
    check(identical(q$index$roots[[1L]]$roles$method,r$B$M))
    check(all(vapply(q$index$requests,function(a)identical(a$study,r$study),logical(1))))
    check(!q$scientific_ir&&!q$scientific_admission&&!q$runnable&&!q$dispatch_authorized)
    check(identical(q$status,"collected_unelaborated")&&length(q$pending)>0L)
    check(identical(q$source_sha256,digest::digest(raw(src),algo="sha256",serialize=FALSE)))
    for(b in q$bodies){
        rec<-fn("sl_reg_get")(reg,b$owner)
        check(identical(lapply(b$entries,function(e)e$syntax),rec$payload$body))
        check(identical(lapply(b$entries,function(e)e$position),as.list(seq_along(b$entries))))
        check(all(vapply(b$entries,function(e)identical(e$owner,b$owner),logical(1))))
    }
    check(isTRUE(fn("sl_c12a_check")(q,raw(src),profile,"c12a",paste0("r",i))))
}
# Small independent grammar fixture, with separate value, target and port spaces.
template<-paste("generate G {","input n : Natural","X ~ Normal(0,1) : n","a = mean(X)","observe(X)","}","method M {","input X : Real","target T : Real","a = X","b : Real = a + 1","output z : Estimate(T) = b","}",sep="\n")
q<-collect(template)
check(length(q$roots)==0L&&length(q$bodies)==2L)
getbody<-function(kind)Filter(function(b)b$owner$kind==kind,q$bodies)[[1L]]
g<-getbody("generator");m<-getbody("method")
check(identical(vapply(g$entries,function(e)e$form,character(1)),c("input_slot","draw","binding","observe")))
check(identical(vapply(m$entries,function(e)e$form,character(1)),c("input_slot","target_slot","binding","binding","output")))
check(identical(vapply(m$entries,function(e)e$namespace,character(1)),c("value","target","value","value","port")))
check(identical(m$entries[[4L]]$syntax$type$value,"Real"))
check(identical(m$entries[[5L]]$syntax$type$arguments[[1L]]$expression$name,"T"))
# No implicit type checking or early evaluation: invalid/unknown expressions
# remain syntax with explicit pending scientific obligations.
x<-collect("method M {\n a = unknown_operation(unknown_value)\n}")
check(!x$runnable&&length(x$pending)>0L)
err(collect("method M {\n a = 1\n a = 2\n}"),"DUPLICATE_LOCAL")
err(collect("generate G {\n X ~ Normal(0,1)\n X = 1\n}"),"DUPLICATE_LOCAL")
err(collect("method M {\n output a : Real = 1\n output a : Real = 2\n}"),"DUPLICATE_LOCAL")
err(collect("method M {\n target T : Real\n target T : Real\n}"),"DUPLICATE_LOCAL")
err(collect("method M {\n a = 1\n}",rev="latest"),"REVISION")
err(fn("sl_c12a_collect")("not raw",profile,"c12a","r1"),"SOURCE")
bad<-q;bad$bodies[[1L]]$entries[[1L]]$position<-99L
err(fn("sl_c12a_check")(bad,raw(template),profile,"c12a","r1"),"DECLARATION_REPLAY")
err(fn("sl_c12a_check")(q,raw(paste0(template,"\n")),profile,"c12a","r1"),"DECLARATION_REPLAY")
changed<-collect(sub("a = X","a = X + 1",template,fixed=TRUE))
err(fn("sl_reg_extend")(q$index$registry,changed$index$registry),"REVISION_CONFLICT")
newrev<-collect(template,rev="r2")
check(!identical(newrev$index$registry,q$index$registry))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C1.2A SCOPED NATIVE DECLARATION COLLECTION PASS; %d focused assertions plus inherited C1.1; 13 original study groups; seven responsibility collections, ordered owner-bound local syntax, replay and immutable revision controls; no scientific IR, typing, admission or execution\n",k))
