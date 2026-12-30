args<-commandArgs(TRUE);stopifnot(length(args)==2L)
library(SimLang,lib.loc=normalizePath(args[2]))
root<-file.path(dirname(normalizePath(args[1])),'planning','phase5-closure','c7-6e10c')
read<-function(n)read.delim(file.path(root,n),stringsAsFactors=FALSE,check.names=FALSE)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('E10C assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
r<-read('REQUIREMENT_DECISIONS.tsv');s<-read('SCOPE_DECISIONS_REQUIRED.tsv');a<-read('ARCHITECTURE_DECISIONS.tsv');p<-read('PROGRAM_DECISIONS.tsv')
check(nrow(r)==287L&&length(unique(r$id))==287L)
check(nrow(s)==15L&&all(s$approval=='PENDING'))
check(sum(r$candidate_review=='RETAIN_ORIGINAL_PHASE6_BOUNDARY')==8L)
check(sum(r$candidate_review=='SCOPED_EVIDENCE_GENERAL_OBLIGATION_OPEN')==14L)
check(nrow(a)==88L&&all(a$candidate_review[a$gate %in% c('TG16','MG07')]=='FREEZE_BLOCKED_PENDING_SCOPE_AND_FINAL_CHECK'))
check(nrow(p)==91L&&sum(p$candidate_review=='ACTUAL_LATER_LOOK_SUPPORTED_TERMINAL_OPEN')==2L)
check(identical(as.character(packageVersion('SimLang')),'0.0.0.9195'))
ns<-asNamespace('SimLang')
for(n in c('sl_c7_scenario_difference_local','sl_c7_shared_normal_fixture_local','sl_c7_registered_runtime_local','sl_c7_registered_penalty_local','sl_c7_registered_failure_local','sl_c7_source_enclosure_local','sl_c7_structured_source_error_local','sl_c7_information_policy_local','sl_c7_scalar_generator_execute_local','sl_c7_estimator_contracts_local','sl_c7_se_source_local')){
    check(exists(n,ns,inherits=FALSE)&&is.function(get(n,ns,inherits=FALSE)))
    check(!n %in% getNamespaceExports('SimLang'))
}
cat(sprintf('C7.6E10C SCOPED NATIVE APPLICABILITY RECORD PASS; %d focused assertions; registered limits retained; freeze blocked pending explicit scope and final qualification\n',k))
