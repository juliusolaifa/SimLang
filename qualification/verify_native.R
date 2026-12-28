args<-commandArgs(TRUE); stopifnot(length(args)==2L)
root<-normalizePath(args[1]); library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang')); profile<-fn('sl_installed_profile')()
n<-0L; check<-function(ok){if(!isTRUE(ok))stop(sprintf("Assertion %d failed: %s",n+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);n<<-n+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed(); typ<-fn('sl_c_type'); bind<-fn('sl_c_binding')
make<-function(a=0,b=1,p=.975,authorized=TRUE,absent=FALSE){
 t<-typ('Real'); e<-list(a=bind(t,authorized=TRUE),b=bind(t,authorized=TRUE),p=bind(t,authorized=authorized));
 o<-list(a=fn('sl_a4_realize')(t,list(as.double(a)),'native','a'),b=fn('sl_a4_realize')(t,list(as.double(b)),'native','b'),p=if(absent)fn('sl_a4_absent')(t,'p')else fn('sl_a4_realize')(t,list(as.double(p)),'native','p'))
 fn('sl_e4_start')(e,o,profile)
}
qeval<-function(s,text='quantile(Normal(a,b),p)')fn('sl_w1c_quantile')(s,text,profile)
val<-function(r)fn('sl_a4_unhex')(r$outcome$payload$items[[1L]]$bits)
decode_bits<-function(h){
 stopifnot(is.character(h),length(h)==1L,!is.na(h),grepl('^[0-9a-f]{16}$',h))
 starts<-seq.int(1L,15L,by=2L)
 rawbytes<-as.raw(strtoi(substring(h,starts,starts+1L),base=16L))
 x<-readBin(rawbytes,what='double',n=1L,size=8L,endian='big')
 stopifnot(length(x)==1L,is.finite(x),identical(writeBin(x,raw(),size=8L,endian='big'),rawbytes))
 x
}
tab<-read.delim(file.path(root,'QUANTILE_REFERENCES.tsv'),colClasses='character',na.strings=NULL)
stopifnot(nrow(tab)==96L,!anyDuplicated(tab$id))
for(i in seq_len(nrow(tab))){
 cat('REFERENCE:',tab$id[i],'\n'); a<-decode_bits(tab$a_bits[i]);b<-decode_bits(tab$b_bits[i]);p<-decode_bits(tab$p_bits[i]);q<-decode_bits(tab$q_bits[i]);
 s<-make(a,b,p); text<-if(tab$law[i]=='Normal')'quantile(Normal(a,b),p)'else'quantile(StudentT(a),p)'
 r<-qeval(s,text);check(r$status=='Available');z<-val(r)
 check(if(q==0)z==0 else abs(z-q)<=5e-11*abs(q));check(identical(r$outcome$type,typ('Real')))
 check(identical(r$element_exactness,list(p==0.5)));check(!r$dispatch_authorized&&r$scientific_admission=='not_established');check(identical(r,qeval(s,text)))
}
s<-make();r<-qeval(s,'quantile(Normal(0,1),0.975)');check(r$status=='Available');check(abs(val(r)-1.959963984540054)<1e-12);check(identical(r$element_exactness,list(FALSE)))
for(p in c(0,1,-.1,1.1)){r<-qeval(make(p=p));check(r$status=='Diagnostic')}
for(text in c('quantile(Normal(0,0),0.5)','quantile(StudentT(0),0.5)','quantile(Poisson(2),0.5)','mean(a)'))check(qeval(s,text)$status=='Diagnostic')
check(qeval(make(authorized=FALSE))$status=='Diagnostic')
r<-qeval(make(absent=TRUE));check(r$status=='Unavailable');check(r$outcome$reasons[[1L]]$code=='QUANTILE_OPERAND_UNAVAILABLE')
r<-qeval(s);check(fn('sl_a4_check_available')(r$outcome,r$outcome$type)$status=='Diagnostic')
check(length(fn('sl_c_catalog')())==52L);check(length(fn('sl_w1c_catalog')())==55L)
check(identical(before,seed()));cat('W1C3 SCOPED NATIVE QUANTILE PASS;',n,'assertions;',nrow(tab),'independent reference cases; no scientific execution\n')
