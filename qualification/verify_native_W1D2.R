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
for(i in which(tab$law=='StudentT')){
 j<-match(sub('StudentT$','Normal',tab$id[i]),tab$id);check(!is.na(j)&&identical(tab$x_bits[i],tab$x_bits[j]))
 x<-vapply(strsplit(tab$x_bits[i],',',fixed=TRUE)[[1L]],decode,numeric(1),USE.NAMES=FALSE)
 sid<-scs[[which(vapply(scs,function(s)s$draw$count==length(x),logical(1)))[1L]]]$id
 cat('REFERENCE:',tab$id[i],tab$id[j],'\n');r<-run(x,sid)
 check(!r$runnable&&!r$dispatch_authorized&&r$admission=='not_established');check(r$observation$custody=='caller_supplied_not_generator_verified')
 check(identical(r$observation$bits,as.list(vapply(x,fn('sl_a4_hex'),character(1),USE.NAMES=FALSE))))
 check(identical(r$methods$Student$session$base,r$methods$NormalApprox$session$base))
 check(setequal(names(r$methods$Student$session$base$env),c('X','n')))
 for(m in c('Student','NormalApprox')){
  o<-r$methods[[m]]$outputs; h<-if(m=='Student')i else j
  check(length(o)==2L&&all(vapply(o,function(a)a$status=='Available',logical(1))))
  est<-o[[1L]];ci<-o$C
  check(close(val(est),decode(tab$mean_bits[h])));check(close(ends(ci),c(decode(tab$lower_bits[h]),decode(tab$upper_bits[h]))))
  check(identical(ci$role$qualifiers$port,ci$port));check(identical(ci$unit,r$unit)&&identical(est$unit,r$unit))
  check(ci$admission=='not_established'&&est$admission=='not_established');check(ci$result$outcome$payload$order_scope=='represented_binary64_only')
  check(identical(ci$result$element_exactness,list(FALSE,FALSE)))
  st<-r$methods[[m]]$session$steps
  check(length(st)==3L);check(close(decode(st[[2L]]$result$outcome$payload$items[[1L]]$bits),decode(tab$sd_bits[h])))
  check(close(decode(st[[3L]]$result$outcome$payload$items[[1L]]$bits),decode(tab$q_bits[h])))
 }
 check(!identical(r$methods$Student$outputs$C$port,r$methods$NormalApprox$outputs$C$port))
 check(isTRUE(verify(r,source,profile,'wave1','r1',metadata,sid,1L,x)))
}
# Reuse last sample/scenario for focused negative controls.
checkerr(run(x[-1L],sid));checkerr(run(replace(x,1L,Inf),sid));checkerr(run(x,'unknown'));checkerr(run(x,sid,0L));checkerr(run(x,sid,2001L))
q<-r;q$methods$Student$outputs$C$admission<-'admitted';checkerr(verify(q,source,profile,'wave1','r1',metadata,sid,1L,x))
checkerr(verify(r,source,profile,'wave1','r1',metadata,sid,2L,x));checkerr(verify(r,source,profile,'wave1','r1',metadata,sid,1L,replace(x,1L,x[1L]+1)))
text<-rawToChar(source);Encoding(text)<-'UTF-8'
change<-function(t){s<-charToRaw(enc2utf8(t));md<-metadata;md$source_sha256<-digest::digest(s,algo='sha256',serialize=FALSE);list(src=s,md=md)}
a<-change(sub('s = sd(X)','s = sd(1)',text,fixed=TRUE));q<-run(x,sid,src=a$src,md=a$md)
check(q$methods$Student$outputs$C$status=='Blocked');check(q$methods$NormalApprox$outputs$C$status=='Available')
a<-change(sub('m = mean(X)','m = μ',text,fixed=TRUE));checkerr(run(x,sid,src=a$src,md=a$md))
# Reverse complete method declarations, preserving all other source statements.
start<-regexpr('    method Student {',text,fixed=TRUE)[1L];mid<-regexpr('    method NormalApprox {',text,fixed=TRUE)[1L];end<-regexpr('    evaluate {',text,fixed=TRUE)[1L]
check(start>0L&&mid>start&&end>mid)
a<-change(paste0(substr(text,1L,start-1L),substr(text,mid,end-1L),substr(text,start,mid-1L),substr(text,end,nchar(text))))
q<-run(x,sid,src=a$src,md=a$md)
for(m in names(r$methods)){check(identical(ends(q$methods[[m]]$outputs$C),ends(r$methods[[m]]$outputs$C)));check(identical(val(q$methods[[m]]$outputs[[1L]]),val(r$methods[[m]]$outputs[[1L]])))}
check(identical(before,seed()));cat('W1D2 SCOPED NATIVE METHOD REALIZATION PASS;',k,'assertions; 12 reused interval reference cases; no admission or scientific execution\n')
