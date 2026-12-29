args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.2C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s));make<-function(lines)paste(c("generate G {",lines,"}"),collapse="\n")
resolve<-function(s,name="G",kind="template",rev="r1")fn("sl_c12c_resolve")(raw(s),profile,"c12c",rev,name,kind)
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-2b-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
src<-make(c("input mu : Real","input n : Natural","X ~ Normal(mu,1) : n","a = mean(X)","b : Real = a + mu",
 "law = Normal(b,1)","Y | X ~ law","c = X[1] + Y","Z | X, Y ~ Normal(c,1)","observe(Y,Z)"))
q<-resolve(src)
check(identical(names(q$inputs),c("mu","n")))
check(identical(names(q$entries),c("X","a","b","law","Y","c","Z")))
check(identical(names(q$draws),c("X","Y","Z")))
check(identical(q$draws$X$parents,character()))
check(identical(q$entries$a$parents,"X"))
check(identical(q$entries$b$parents,"X"))
check(identical(q$entries$law$parents,"X"))
check(identical(q$draws$Y$parents,"X"))
check(identical(q$entries$c$parents,c("X","Y")))
check(identical(q$draws$Z$parents,c("X","Y")))
check(identical(q$draws$X$dimension$status,"unresolved"))
check(identical(q$draws$X$type$kind,"array"))
check(identical(q$draws$Y$type$domain,"Real"))
check(identical(names(q$observed),c("Y","Z")))
check(identical(q$observed$Y$parents,"Y")&&identical(q$observed$Z$parents,"Z"))
check(setequal(q$private_names,c("mu","n","X","a","b","law","c")))
check(all(vapply(q$entries,function(e)!e$randomization_requested&&is.null(e$value),logical(1))))
check(!q$scientific_ir&&!q$scientific_admission&&!q$authorization_granted&&!q$runnable&&!q$dispatch_authorized)
check(isTRUE(fn("sl_c12c_check")(q,raw(src),profile,"c12c","r1","G")))
# Independent frontier references: each pair of direct draw or alias parents.
for(i in 1:8){
    s<-make(c("A ~ Normal(0,1)","B ~ Normal(0,1)","a = A + A","b = B + 1",
      if(i%%2L==0L)"c = a + b"else"c = a + a",
      if(i%%3L==0L)"D ~ Normal(b,1)"else"D ~ Normal(c,1)","e = D + A","observe(e)"))
    z<-resolve(s)
    expected<-if(i%%3L==0L)"B"else if(i%%2L==0L)c("A","B")else"A"
    check(identical(z$draws$D$parents,expected))
    check(identical(z$entries$e$parents,c("A","D")))
    check(length(z$draws)==3L)
}
for(i in 0:12){
    z<-resolve(make(c(paste0("X ~ Normal(0,1) : ",i),"Y = X","observe(Y)")))
    check(identical(z$draws$X$dimension$value,as.integer(i)))
    check(identical(z$entries$Y$type,z$draws$X$type))
    check(identical(z$entries$Y$parents,"X"))
}
z<-resolve(make(c("N ~ Poisson(2)","X ~ Normal(0,1) : N","observe(X)")))
check(identical(z$draws$X$parents,"N"))
check(identical(z$draws$X$dimension$status,"unresolved"))
# Inline generator attached to an original Book II study root, no design selection.
z0<-sl_read(file.path(root,"c1-1","book-13-source.qmd"))
ll<-strsplit(rawToChar(z0),"\n",fixed=TRUE)[[1L]]
fence<-strrep(intToUtf8(96L),3L);i<-which(ll==paste0(fence,"simlang"))[1L];j<-which(seq_along(ll)>i&ll==fence)[1L]
normal<-paste(ll[seq.int(i+1L,j-1L)],collapse="\n")
a<-resolve(normal,"NormalMean","inline")
check(identical(a$owner,a$root$B$G[[1L]]))
check(identical(names(a$draws),"X"))
check(identical(names(a$observed),"X"))
check(length(a$root$B)==7L&&!a$runnable)
# Invalid scientific declaration/refusal controls.
err(resolve(make(c("a = b","b = 1","observe(a)"))),"GENERATOR_REFERENCE")
err(resolve(make(c("X ~ Normal(0,1)","a = X","Y | a ~ Normal(a,1)","observe(Y)"))),"GENERATOR_PARENTS")
err(resolve(make(c("X ~ Normal(0,1)","Y | X ~ Normal(0,1)","observe(Y)"))),"GENERATOR_PARENTS")
err(resolve(make(c("A ~ Normal(0,1)","B ~ Normal(0,1)","Y | A ~ Normal(A+B,1)","observe(Y)"))),"GENERATOR_PARENTS")
err(resolve(make(c("X ~ Normal(0,1) : -1","observe(X)"))),"DIMENSION_DOMAIN")
err(resolve(make(c("X ~ Normal(0,1) : 1.5","observe(X)"))),"DIMENSION_DOMAIN")
err(resolve(make(c("X ~ Normal(0,0)","observe(X)"))),"LOCAL_DOMAIN")
err(resolve(make(c("X ~ Normal(0,1)","observe(Y)"))),"GENERATOR_OBSERVE")
err(resolve(make(c("X ~ Normal(0,1)","observe(X)","Y = X"))),"GENERATOR_OBSERVE")
err(resolve(make(c("X ~ Normal(0,1)","X = 1","observe(X)"))),"DUPLICATE_LOCAL")
bad<-q;bad$draws$Z$parents<-character()
err(fn("sl_c12c_check")(bad,raw(src),profile,"c12c","r1","G"),"GENERATOR_REPLAY")
err(fn("sl_c12c_check")(q,raw(paste0(src,"\n")),profile,"c12c","r1","G"),"GENERATOR_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.2C SCOPED NATIVE GENERATOR BINDING PASS; %d focused assertions plus inherited C1.2B/A and C1.1; source-bound inline/template candidates, deterministic alias frontier, scalar draw contracts and observation projection; no RNG, scientific IR, authorization or admission\n",k))
