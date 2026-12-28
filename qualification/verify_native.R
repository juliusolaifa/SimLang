args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();typ<-fn('sl_c_type');binding<-fn('sl_c_binding');realize<-fn('sl_a4_realize')
decode<-function(h){stopifnot(is.character(h),length(h)==1L,grepl('^[0-9a-f]{16}$',h));a<-seq.int(1L,15L,2L);b<-as.raw(strtoi(substring(h,a,a+1L),16L));z<-readBin(b,'double',1L,8L,endian='big');stopifnot(is.finite(z),identical(writeBin(z,raw(),size=8L,endian='big'),b));z}
make<-function(x,authorized=TRUE,absent=FALSE){
 t<-typ('Real',list(fn('sl_c_dim')(length(x))));nt<-typ('PositiveInteger')
 e<-list(X=binding(t,authorized=authorized),n=binding(nt,authorized=TRUE))
 o<-list(X=if(absent)fn('sl_a4_absent')(t,'X')else realize(t,as.list(x),'native','X',as.integer(length(x))),n=realize(nt,list(as.double(length(x))),'native','n'))
 fn('sl_w1c4_start')(fn('sl_e4_start')(e,o,profile),profile)
}
bind<-function(s,name,source)fn('sl_w1c4_bind')(s,name,source,profile)
ev<-function(s,text)fn('sl_w1c4_evaluate')(s,text,profile)
val<-function(r)fn('sl_a4_unhex')(r$outcome$payload$items[[1L]]$bits)
ends<-function(r)c(decode(r$outcome$payload$lower_bits),decode(r$outcome$payload$upper_bits))
close<-function(x,y)all(abs(x-y)<=5e-11*pmax(1,abs(y)))
tab<-read.delim(file.path(root,'INTERVAL_REFERENCES.tsv'),colClasses='character',na.strings=NULL)
stopifnot(nrow(tab)==12L,!anyDuplicated(tab$id))
for(i in seq_len(nrow(tab))){
 cat('REFERENCE:',tab$id[i],'\n');x<-vapply(strsplit(tab$x_bits[i],',',fixed=TRUE)[[1L]],decode,numeric(1),USE.NAMES=FALSE);check(length(x)==as.integer(tab$n[i]))
 s<-make(x);a<-bind(s,'m','mean(X)');check(a$status=='Committed');check(close(val(a$result),decode(tab$mean_bits[i])));s<-a$session
 a<-bind(s,'s','sd(X)');check(a$status=='Committed');check(close(val(a$result),decode(tab$sd_bits[i])));check(identical(a$result$element_exactness,list(FALSE)));s<-a$session
 a<-bind(s,'c',if(tab$law[i]=='StudentT')'quantile(StudentT(n - 1), 0.975)'else'quantile(Normal(0,1), 0.975)');check(a$status=='Committed');check(close(val(a$result),decode(tab$q_bits[i])));check(identical(a$result$element_exactness,list(FALSE)));s<-a$session
 r<-ev(s,'interval(m - c × s / sqrt(n), m + c × s / sqrt(n))');check(r$status=='Available');check(close(ends(r),c(decode(tab$lower_bits[i]),decode(tab$upper_bits[i]))));check(identical(r$outcome$payload$order_scope,'represented_binary64_only'));check(identical(r$element_exactness,list(FALSE,FALSE)));check(!r$dispatch_authorized&&r$scientific_admission=='not_established');check(identical(r,ev(s,'interval(m - c × s / sqrt(n), m + c × s / sqrt(n))')))
 h<-ev(s,'c × s / sqrt(n)');check(h$status=='Available');check(identical(h$element_exactness,list(FALSE)));check(identical(h$outcome$payload$items[[1L]]$relation,'rounded_unbounded'));check(fn('sl_a4_check_available')(h$outcome,h$outcome$type)$status=='Diagnostic')
 check(ev(s,'c > 0')$status=='Unavailable');check(bind(s,'s','1')$status=='Diagnostic')
 bad<-s;bad$steps[[2L]]$result$element_exactness<-list(TRUE);check(ev(bad,'s')$status=='Diagnostic')
 bad<-s;bad$steps[[3L]]$source<-'1';check(ev(bad,'c')$status=='Diagnostic')
}
s<-make(c(1,2,3));r<-ev(s,'interval(1,2)');check(r$status=='Available');check(identical(ends(r),c(1,2)));check(r$outcome$payload$order_scope=='exact_on_inputs');check(fn('sl_a4_check_available')(r$outcome,r$outcome$type)$status=='Diagnostic')
r<-ev(s,'interval(2,2)');check(r$status=='Available');check(identical(ends(r),c(2,2)))
check(ev(s,'interval(2,1)')$status=='Diagnostic');check(ev(s,'interval(X,2)')$status=='Diagnostic');check(ev(s,'interval(unknown,2)')$status=='Diagnostic')
check(bind(s,'C','interval(1,2)')$status=='Diagnostic');check(ev(s,'interval(sd(X),2)')$status=='Diagnostic')
a<-bind(s,'z','sd(X)');check(a$status=='Committed');r<-ev(a$session,'interval(z,0)');check(r$status=='Unavailable');check(r$outcome$reasons[[1L]]$code=='UNRESOLVED_INTERVAL_ORDER')
a<-bind(make(c(1,2,3),absent=TRUE),'s','sd(X)');check(a$status=='Committed');r<-ev(a$session,'interval(0,s)');check(r$status=='Unavailable');check(r$outcome$reasons[[1L]]$code=='INTERVAL_OPERAND_UNAVAILABLE')
check(bind(make(c(1,2,3),authorized=FALSE),'s','sd(X)')$status=='Diagnostic')
a<-bind(make(c(7,7,7)),'s','sd(X)');check(a$status=='Committed');check(identical(a$result$element_exactness,list(TRUE)));check(ev(a$session,'interval(7-s,7+s)')$status=='Available')
check(length(fn('sl_c_catalog')())==52L);check(length(fn('sl_w1c_catalog')())==55L)
check(identical(before,seed()));cat('W1C4 SCOPED NATIVE MATHEMATICAL COMPOSITION PASS;',k,'assertions;',nrow(tab),'independent interval reference cases; no scientific execution\n')
