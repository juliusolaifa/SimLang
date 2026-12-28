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
before<-seed(); p<-fn('sl_w1d1_contracts')(source,profile,'wave1','r1',metadata)
scs<-p$static$semantic$scenarios
f<-fn('sl_w1d2_realize'); verify<-fn('sl_w1d2_check')
run<-function(x,sid,rep=1L,src=source,md=metadata)f(src,profile,'wave1','r1',md,sid,rep,x)
checkerr<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
decode<-function(h){z<-fn('sl_a4_unhex')(h);stopifnot(is.finite(z),identical(fn('sl_a4_hex')(z),h));z}
val<-function(o)decode(o$result$outcome$payload$items[[1L]]$bits)
ends<-function(o)c(decode(o$result$outcome$payload$lower_bits),decode(o$result$outcome$payload$upper_bits))
close<-function(x,y)all(abs(x-y)<=5e-11*pmax(1,abs(y)))
tab<-read.delim(file.path(root,'INTERVAL_REFERENCES.tsv'),colClasses='character',na.strings=NULL)
check(nrow(tab)==12L&&!anyDuplicated(tab$id))
admit<-fn('sl_w1d3_admit'); validate<-fn('sl_w1d3_check')
view<-function(r,x,sid,rep=1L,src=source,md=metadata)admit(r,src,profile,'wave1','r1',md,sid,rep,x)
for(i in which(tab$law=='StudentT')) {
 j<-match(sub('StudentT$','Normal',tab$id[i]),tab$id)
 x<-vapply(strsplit(tab$x_bits[i],',',fixed=TRUE)[[1L]],decode,numeric(1),USE.NAMES=FALSE)
 for(sc in Filter(function(s)s$draw$count==length(x),scs)) {
  sid<-sc$id;r<-run(x,sid);a<-view(r,x,sid)
  check(a$scope=='caller_supplied_fixture_only'&&!a$registered_stochastic_admission&&!a$aggregation_authorized&&!a$dispatch_authorized)
  check(a$reference$status=='FixtureExactReference'); truth<-decode(a$reference$outcome$payload$items[[1L]]$bits)
  check(truth %in% c(0,1));check(identical(a$observation,r$observation))
  for(m in c('Student','NormalApprox')) {
   h<-if(m=='Student')i else j; ci<-a$rows[[m]]$C;est<-a$rows[[m]][[1L]]
   check(ci$status=='FixtureAdmitted'&&est$status=='FixtureAdmitted')
   check(identical(ci$membership,as.integer(decode(tab$lower_bits[h])<=truth&&truth<=decode(tab$upper_bits[h]))))
   check(ci$representation=='represented_binary64_only');check(is.null(est$membership))
   check(identical(ci$role$identity,a$reference$role$identity));check(identical(ci$evidence,r$methods[[m]]$outputs$C))
  }
  check(!identical(a$rows$Student$C$port,a$rows$NormalApprox$C$port))
 }
}
check(isTRUE(validate(a,r,source,profile,'wave1','r1',metadata,sid,1L,x)))
q<-a;q$rows$Student$C$membership<-1L-q$rows$Student$C$membership;checkerr(validate(q,r,source,profile,'wave1','r1',metadata,sid,1L,x))
q<-r;q$methods$Student$outputs$C<-q$methods$NormalApprox$outputs$C;checkerr(view(q,x,sid))
q<-r;q$observation$custody<-'generator_verified';checkerr(view(q,x,sid))
checkerr(view(r,x,sid,2L));checkerr(view(r,x,scs[[1L]]$id));checkerr(view(r,replace(x,1L,x[1L]+1),sid))
mem<-fn('sl_w1d3_membership');hex<-fn('sl_a4_hex'); test<-function(a,b,t)mem(hex(a),hex(b),hex(t))
check(test(0,1,0)==1L);check(test(0,1,1)==1L);check(test(0,0,0)==1L);check(test(0,0,2^-1074)==0L);check(test(0,1,1+2^-52)==0L);check(test(0,1,-2^-1074)==0L);checkerr(test(1,0,0))
text<-rawToChar(source);Encoding(text)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('s = sd(X)','s = sd(1)',text,fixed=TRUE)));md<-metadata;md$source_sha256<-digest::digest(src,algo='sha256',serialize=FALSE)
q<-run(x,sid,src=src,md=md);b<-view(q,x,sid,src=src,md=md)
check(b$rows$Student$C$status=='Blocked'&&is.null(b$rows$Student$C$membership));check(b$rows$NormalApprox$C$status=='FixtureAdmitted')
check(identical(before,seed()));cat('W1D3 SCOPED NATIVE FIXTURE ADMISSION PASS;',k,'assertions; 12 reused interval references across both target values; no stochastic admission or execution\n')
