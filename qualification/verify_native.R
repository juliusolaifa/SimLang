args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','SupportRecovery.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='SupportRecovery'&sr$kind=='study']))
compile<-function(s)fn('sl_w3c1_contracts')(s,profile,'wave3','r1')
p<-compile(s);hash<-fn('sl_w1e4_hash');hex<-fn('sl_a4_hex');decode<-fn('sl_a4_unhex')
top<-fn('sl_w3c3_top');loss<-fn('sl_w3c3_set_loss');score<-fn('sl_w3c3_scores_local')
realize<-function(i,j,x,y,s0=s)fn('sl_w3c3_realize')(s0,profile,'wave3','r1',compile(s0)$scenarios[[i]]$id,j,x,y)
verify<-function(q,i,j,x,y)fn('sl_w3c3_check')(q,s,profile,'wave3','r1',p$scenarios[[i]]$id,j,x,y)
cat('W3C3 INDEPENDENT EXHAUSTIVE TIE AND SET LOSS REFERENCES\n');flush.console()
# Independent rank of each index: count strictly larger scores, then equal
# scores with smaller index. No use of the implementation's sorting rule.
ref_top<-function(v,k){
    rank<-vapply(seq_along(v),function(i)1L+sum(v>v[i])+sum(v==v[i]&seq_along(v)<i),integer(1))
    as.integer(which(rank<=k))
}
gr<-expand.grid(rep(list(c(0,1,2)),4),KEEP.OUT.ATTRS=FALSE)
for(i in seq_len(nrow(gr)))for(j in 1:4){
    v<-as.double(unlist(gr[i,],use.names=FALSE));a<-top(v,as.integer(j));b<-ref_top(v,j)
    check(identical(unlist(a$indices,use.names=FALSE),b)&&length(a$indices)==j)
    check(identical(a$policy,'descending_represented_score_then_ascending_index_r1'))
    check(decode(a$cutoff_bits)==min(v[b])&&identical(unlist(a$cutoff_tie_indices,use.names=FALSE),as.integer(which(v==min(v[b])))))
    check(identical(a$tie_crosses_cutoff,any(v[-b]==min(v[b]))))
}
sets<-lapply(0:15,function(k)as.integer(which(as.logical(intToBits(k)[1:4]))))
for(a in sets)for(b in sets){
    z<-loss(a,b,4L);expected<-sum(xor(1:4 %in% a,1:4 %in% b))
    check(z$loss==expected&&z$exact&&identical(z$loss,loss(b,a,4L)$loss))
    check(identical(z$false_positive,as.list(as.integer(which(1:4 %in% a&!1:4 %in% b))))&&identical(z$false_negative,as.list(as.integer(which(1:4 %in% b&!1:4 %in% a)))))
}
err(top(c(1,NA_real_),1L));err(top(c(1,-1),1L));err(top(c(1,Inf),1L));err(top(c(1,2),0L));err(top(c(1,2),3L))
err(loss(c(1L,1L),2L,4L));err(loss(0L,2L,4L));err(loss(5L,2L,4L));err(loss(1.0,2L,4L))
cat('W3C3 SOURCE-BOUND SUPPLIED OBSERVATIONS\n');flush.console()
for(i in seq_along(p$scenarios)){
    sc<-p$scenarios[[i]];n<-sc$n;d<-sc$p
    for(j in 1:2){
        # Deterministic dyadic/integer operands; independent matrix orientation
        # and integer-valued dot products are exact in these fixtures.
        X<-outer(seq_len(n),seq_len(d),function(a,b)((a*7+b*3+j*a*b)%%17)-8)
        y<-as.double((seq_len(n)*(j+2L))%%11L-5L)
        if(j==2L){X[,2]<-X[,1];X[,3]<- -X[,1]}
        x<-as.double(t(X));v<-as.vector(abs(crossprod(X,y)));b<-ref_top(v,2L)
        q<-realize(i,j,x,y);r<-q$record;m<-r$method;e<-r$evaluation
        check(r$status=='Available'&&m$status=='Available'&&e$status=='Available'&&!r$scientific_admission&&!r$dispatch_authorized)
        check(identical(q$sha256,hash(r))&&identical(r$method_sha256,hash(m))&&identical(r$evaluation_sha256,hash(e)))
        check(identical(m$observation_sha256,hash(r$observation))&&identical(e$method_sha256,r$method_sha256))
        check(identical(fn('sl_c4_values')(m$score$outcome),v)&&identical(unlist(m$selection$indices,use.names=FALSE),b))
        check(identical(e$reference_indices,list(1L,2L))&&e$contribution$loss==sum(xor(seq_len(d) %in% b,seq_len(d) %in% 1:2)))
        check(identical(m$role,sc$role)&&identical(e$target,sc$truth$identity)&&identical(e$estimate_port,m$port))
        check(m$access$status=='authorized'&&!m$access$oracle&&e$reference_access$status=='authorized'&&e$access$status=='authorized')
        check(identical(r$observation$custody,'caller_supplied_not_generator_verified')&&identical(r$unit$replicate,as.integer(j)))
        if(i==1L&&j==1L){
            check(verify(q,i,j,x,y))
            bad<-q;bad$record$method$selection$indices<-list(3L,4L);bad$record$method_sha256<-hash(bad$record$method);bad$sha256<-hash(bad$record)
            err(verify(bad,i,j,x,y));err(verify(q,i,j,x,y+1))
        }
    }
    cat('W3C3 SCENARIO:',n,d,'two supplied matrix references\n');flush.console()
}
# Full ties select the lowest coordinate indices, not the private support.
x<-rep(0,1000);y<-rep(1,50);q<-realize(1L,1L,x,y)
check(q$record$method$selection$tie_crosses_cutoff&&identical(q$record$method$selection$indices,list(1L,2L)))
txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
changed<-charToRaw(enc2utf8(sub('indices = [1, 2]','indices = [3, 4]',txt,fixed=TRUE)))
z<-realize(1L,1L,x,y,changed)
check(identical(q$record$method$selection,z$record$method$selection)&&z$record$evaluation$contribution$loss==4L&&q$record$evaluation$contribution$loss==0L)
err(realize(1L,1L,rep(0,999),y));err(realize(1L,1L,x,c(rep(1,49),Inf)));err(realize(1L,0L,x,y))
# Numerical failures remain withheld; no substitute score or selected set.
r<-score(c(.Machine$double.xmax,1),2.0,1L,2L,profile)
check(r$status!='Available')
tiny<-decode('0000000000000001');r<-score(c(tiny,1),0.5,1L,2L,profile);check(r$status!='Available')
q<-realize(1L,1L,c(.Machine$double.xmax,rep(0,999)),c(2,rep(0,49)))
check(q$record$status=='Withheld'&&is.null(q$record$method$selection)&&is.null(q$record$evaluation$contribution))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3C3 SCOPED NATIVE STRUCTURED SCREENING AND SET LOSS PASS; %d assertions; 324 independent top-index cases, 256 set-pair references, eight supplied matrices across four shapes, deterministic represented ties, exact support loss, private truth isolation, strict replay and numerical refusals; no registered screening execution or full campaign\n',k))
