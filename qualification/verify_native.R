args<-commandArgs(TRUE); stopifnot(length(args)==2L)
root<-normalizePath(args[1]); library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang')); profile<-fn('sl_installed_profile')()
n<-0L; check<-function(ok){stopifnot(isTRUE(ok));n<<-n+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed(); typ<-fn('sl_c_type'); dimn<-fn('sl_c_dim'); bind<-fn('sl_c_binding')
make<-function(x,authorized=TRUE,absent=FALSE){t<-typ('Real',list(dimn(length(x))));o<-if(absent)fn('sl_a4_absent')(t,'X')else fn('sl_a4_realize')(t,as.list(as.double(x)),'native','X',as.integer(length(x))); fn('sl_e4_start')(list(X=bind(t,authorized=authorized)),list(X=o),profile)}
evalsd<-function(s,text='sd(X)')fn('sl_w1c_sd')(s,text,profile)
val<-function(r)fn('sl_a4_unhex')(r$outcome$payload$items[[1L]]$bits)
close<-function(a,b) if(b==0) a==0 else abs(a-b)<=max(abs(b)*5e-14, 2^-1074)
tab<-read.delim(file.path(root,'SD_REFERENCES.tsv'),colClasses='character',na.strings=NULL)
for(i in seq_len(nrow(tab))){x<-as.double(strsplit(tab$inputs[i],',',fixed=TRUE)[[1L]]);r<-evalsd(make(x));expected<-tab$status[i]
 if(expected=='Available'){check(r$status=='Available');check(close(val(r),as.double(tab$reference[i])));check(identical(r$outcome$type,typ('NonnegativeReal')));check(identical(r$element_exactness,list(all(x==x[1L]))));check(r$outcome$provenance$origin=='sample_sd');check(!r$dispatch_authorized&&r$scientific_admission=='not_established');check(identical(r,evalsd(make(x)))); if(length(x)>2L)check(close(val(evalsd(make(rev(x)))),val(r)))
 }else{check(r$status=='Unavailable');check(r$outcome$reasons[[1L]]$code==expected)}
}
for(x in list(numeric(),1)){r<-evalsd(make(x));check(r$status=='Diagnostic');check(r$outcome$code=='MATHEMATICAL_DOMAIN')}
r<-evalsd(make(c(1,2),FALSE));check(r$status=='Diagnostic');check(r$outcome$code=='UNAUTHORIZED_NAME')
r<-evalsd(make(c(1,2),absent=TRUE));check(r$status=='Unavailable');check(r$outcome$reasons[[1L]]$code=='SD_OPERAND_UNAVAILABLE');check(length(r$outcome$reasons[[1L]]$prior)>0L)
r<-evalsd(make(c(1,2,3)), 'sd(X + 10)');check(r$status=='Available');check(close(val(r),1))
r<-evalsd(make(c(1,2,3)), 'sd(vector([1,2,3]))');check(r$status=='Available');check(close(val(r),1))
r<-evalsd(make(c(1,2,3)), 'sd(vector([0.1,0.1]))');check(r$status=='Unavailable');check(r$outcome$reasons[[1L]]$code=='UNRESOLVED_ZERO_SD')
s<-make(c(1,2,3));s$inputs$X$provenance$origin<-'sample_sd';check(evalsd(s)$status=='Diagnostic')
check(evalsd(make(c(1,2)), 'mean(X)')$status=='Diagnostic')
s<-make(c(1,2,3));r<-evalsd(s);check(fn('sl_a4_check_available')(r$outcome,r$outcome$type)$status=='Diagnostic')
check(length(fn('sl_c_catalog')())==52L);check(length(fn('sl_w1c_catalog')())==55L)
r<-fn('sl_e4_evaluate')(s,'mean(X)',profile);check(r$status=='Available');check(val(r)==2)
check(identical(before,seed()));cat('W1C2 SCOPED NATIVE SAMPLE SD PASS;',n,'assertions;',nrow(tab),'independent reference cases; no scientific execution\n')
