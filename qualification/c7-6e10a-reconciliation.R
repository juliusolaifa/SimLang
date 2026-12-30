args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('E10A assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
ns<-asNamespace('SimLang')
p<-file.path(dirname(root),'SimLang')
o<-read.delim(file.path(dirname(root),'planning','phase5-closure','c7-6e10a','CURRENT_OWNERSHIP.tsv'),check.names=FALSE,stringsAsFactors=FALSE)
check(nrow(o)==129L&&length(unique(o$path))==129L)
for(path in o$path){
    ast<-parse(file.path(dirname(root),path),keep.source=FALSE)
    check(is.expression(ast))
}
# Native namespace identity and common numerical owners, not a universal dependency proof.
names<-c('sl_c7_registered_penalty_local','sl_c7_registered_runtime_local','sl_c7_scenario_difference_local','sl_c7_shared_normal_fixture_local','sl_c4_population_states','sl_c4_nonnegative_contributions','sl_c4_scalar_functional','sl_w2f2_execute','sl_w2f3_run','sl_5c_normal','sl_key_token')
for(n in names){
    check(exists(n,ns,inherits=FALSE))
    f<-get(n,ns,inherits=FALSE);check(is.function(f)&&identical(environment(f),ns))
    check(!n %in% getNamespaceExports('SimLang'))
}
check(identical(as.character(packageVersion('SimLang')),'0.0.0.9195'))
cat(sprintf('C7.6E10A SCOPED NATIVE INVENTORY AND NAMESPACE PASS; %d focused assertions; exact inventory reconciliation, no general capability promotion or phase6 authorization\n',k))
