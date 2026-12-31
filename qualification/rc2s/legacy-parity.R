args <- commandArgs(TRUE)
stopifnot(length(args)==2L)
library(SimLang,lib.loc=normalizePath(args[[2L]]))
root <- normalizePath(args[[1L]])
fn <- function(n)get(n,asNamespace('SimLang'))
assertions <- 0L
check <- function(ok) {
    assertions <<- assertions+1L
    if(!isTRUE(ok))stop(sprintf('RC2S legacy parity assertion %d failed: %s',
        assertions,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE)
}
seed <- function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))
    get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL
before <- seed()
kind <- RNGkind()
frozen <- read.delim(file.path(root,'qualification','c2-8','SIGNATURES.tsv'),
    colClasses='character',check.names=FALSE,quote='',comment.char='')
catalog <- fn('sl_c2_catalog')('canonical')
discover <- fn('sl_c2_discover')('canonical')
check(length(catalog)==55L&&nrow(frozen)==55L&&identical(names(catalog),names(discover$entries)))
for(i in seq_len(nrow(frozen))){
    r <- frozen[i,]
    s <- fn('sl_c2_lookup')(r$form,r$id,r$revision,'canonical')
    check(identical(s$rule,r$rule)&&identical(s$id,r$id))
}
for(law in names(Filter(function(s)s$rule=='distribution',catalog))){
    r <- fn('sl_c2_law_capabilities')(catalog[[law]]$id)
    check(r$descriptor=='exact_parameter_evidence_required'&&!r$sampling_authorized&&
        !r$scientific_admission&&!r$dispatch_authorized&&r$density_mass=='not_realized'&&r$cdf=='not_realized')
}
profile <- fn('sl_installed_profile')()
base <- fn('sl_e4_start')(profile=profile)
run <- function(expr,rc2=FALSE)fn('sl_e4_core')(expr,profile,list(),list(),'legacy-parity',rc2=rc2)
value <- function(r)fn('sl_c4_values')(r$outcome)
for(x in c('mean(vector([1,2,3]))','trace(matrix([[2,1],[3,4]]))','det(matrix([[2,1],[3,4]]))',
           'inverse(matrix([[2,1],[1,1]]))','transpose(matrix([[2,1],[3,4]]))',
           'sum(i, over = i, domain = indices(vector([0,0,0])))')){
    a <- run(x)
    b <- run(x,TRUE)
    check(identical(a$status,'Available')&&identical(a$outcome,b$outcome)&&
        identical(a$static$operations,b$static$operations)&&
        identical(a$element_exactness,b$element_exactness))
}
check(identical(value(fn('sl_w1c_sd')(base,'sd(vector([1,2,3]))',profile)),1))
check(identical(value(run('quantile(Normal(0,1),0.5)',TRUE)),0))
check(identical(kind,RNGkind())&&identical(before,seed()))
cat(sprintf('RC2S LEGACY PARITY PASS; %d focused assertions; frozen C2 registry and descriptors, inherited arrays, binders, W1C SD and RC2 quantile\n',assertions))
