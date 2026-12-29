args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','QuadraticOptimization.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='QuadraticOptimization'&sr$kind=='study']))
compile<-function(s)fn('sl_w3b1_contracts')(s,profile,'wave3','r1')
verify<-function(p,s)fn('sl_w3b1_check')(p,s,profile,'wave3','r1')
p<-compile(s)
realize<-function(i,j,x)fn('sl_w3b2_realize')(s,profile,'wave3','r1',p$scenarios[[i]]$id,j,x)
audit<-function(q,i,j,x)fn('sl_w3b2_check')(q,s,profile,'wave3','r1',p$scenarios[[i]]$id,j,x)
sum_exact<-fn('sl_w3b2_sum');round_exact<-fn('sl_w3b2_round');hex<-fn('sl_a4_hex');decode<-fn('sl_a4_unhex');hash<-fn('sl_w1e4_hash')
check(identical(p$source_sha256,sha(s))&&verify(p,s))
cat('W3B2 INDEPENDENT SMALL INTEGER RATIONAL REFERENCES\n');flush.console()
# Independent integer numerator/denominator cases: small dyadics, integer
# sums exact in binary64, one correctly rounded hardware division.
for(n in 1:12)for(j in -3:3){
    x<-as.double((seq_len(n)*7L+j*11L)%%31L-15L)/8
    total<-sum(x);expected<-total/n;q<-sum_exact(x);r<-round_exact(q,0)
    check(identical(hex(r$value),hex(if(expected==0)0.0 else expected)))
    check(identical(q$denominator,as.integer(n))&&q$sign==sign(total))
    check(identical(r$relation,if(expected*n==total&& n %in% c(1,2,4,8))'exact'else r$relation))
}
cat('W3B2 MIDPOINT, CANCELLATION AND EXTREME RANGE CONTROLS\n');flush.console()
tiny<-decode('0000000000000001');mx<-.Machine$double.xmax
cases<-list(
    list(x=c(1,1+2^-52),expected=1,relation='correctly_rounded'),
    list(x=c(1+2^-52,1+2*2^-52),expected=1+2*2^-52,relation='correctly_rounded'),
    list(x=c(-1,-1-2^-52),expected=-1,relation='correctly_rounded'),
    list(x=c(tiny,0),expected=0,relation='correctly_rounded'),
    list(x=c(tiny,2*tiny),expected=2*tiny,relation='correctly_rounded'),
    list(x=c(mx,mx),expected=mx,relation='exact'),
    list(x=c(mx,-mx,3),expected=1,relation='exact'),
    list(x=c(mx,1,-mx,1),expected=.5,relation='exact'),
    list(x=c(mx,-mx,tiny),expected=0,relation='correctly_rounded'),
    list(x=c(mx,-mx),expected=0,relation='exact'),
    list(x=c(-0,0),expected=0,relation='exact'),
    list(x=c(1,0,0),expected=1/3,relation='correctly_rounded'))
for(a in cases){
    q<-sum_exact(a$x)
    for(v in c(0,mx,mean(a$x))){
        z<-round_exact(q,v);check(identical(hex(z$value),hex(a$expected))&&identical(z$relation,a$relation))
    }
    check(identical(q,sum_exact(rev(a$x))))
}
err(sum_exact(numeric()));err(sum_exact(c(1,Inf)));err(sum_exact(c(1,NA_real_)));err(sum_exact(1:3));err(sum_exact(setNames(1.0,'x')))
cat('W3B2 SOURCE-BOUND MINIMIZER AND UNIQUE SELECTION\n');flush.console()
for(i in seq_along(p$scenarios)){
    n<-p$scenarios[[i]]$count
    for(j in 1:2){
        x<-as.double(seq_len(n)-j)/8
        q<-realize(i,j,x);r<-q$record
        check(r$status=='Available'&&r$selection$status=='Available'&&!r$scientific_admission&&!r$dispatch_authorized)
        check(identical(q$sha256,hash(r))&&identical(r$minimizer_sha256,hash(r$minimizer))&&identical(r$selection$minimizer_sha256,r$minimizer_sha256))
        check(r$minimizer$cardinality==1L&&r$minimizer$represented_element_is_exact_minimizer&&r$selection$relation=='exact')
        check(identical(r$selection$bits,hex(sum(x)/n)))
        check(identical(r$role,p$scenarios[[i]]$role)&&identical(r$port,r$role$qualifiers$port)&&r$access$status=='authorized')
        check(identical(r$observation$custody,'caller_supplied_not_generator_verified')&&identical(r$unit$replicate,as.integer(j)))
        check(audit(q,i,j,x))
        bad<-q;bad$record$minimizer$cardinality<-2L;bad$record$minimizer_sha256<-hash(bad$record$minimizer);bad$record$selection$minimizer_sha256<-bad$record$minimizer_sha256;bad$sha256<-hash(bad$record)
        err(audit(bad,i,j,x));err(audit(q,i,j,x+1))
    }
}
x<-c(1,rep(0,19));q<-realize(1L,1L,x)
check(q$record$selection$relation=='correctly_rounded'&&!q$record$minimizer$represented_element_is_exact_minimizer&&identical(q$record$selection$bits,hex(1/20)))
x<-c(tiny,rep(0,19));q<-realize(1L,1L,x)
check(q$record$status=='Unavailable'&&q$record$selection$reason=='NONZERO_UNDERFLOW'&&is.null(q$record$selection$bits)&&q$record$minimizer$cardinality==1L)
err(realize(1L,1L,rep(0,19)));err(realize(1L,1L,c(rep(0,19),Inf)));err(realize(1L,0L,rep(0,20)))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3B2 SCOPED NATIVE QUADRATIC REALIZATION PASS; %d assertions; 84 independent rational references, 12 extreme and midpoint fixtures, twelve source-bound supplied samples, exact singleton versus rounded projection, strict replay; no generator custody or scientific admission\n',k))
