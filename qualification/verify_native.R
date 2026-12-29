args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave3','RegressionComparison.study.siml'))
sr<-read.delim(file.path(root,'wave3','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='RegressionComparison'&sr$kind=='study']))
original<-s;txt<-rawToChar(s);Encoding(txt)<-'UTF-8'
s<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 3',txt,fixed=TRUE)))
p<-fn('sl_w3d1_contracts')(s,profile,'wave3','r1')
registry<-fn('sl_w3d3_registry')();hash<-fn('sl_w1e4_hash');decode<-fn('sl_a4_unhex')
reduce<-fn('sl_w3d4_reduce_local');delta<-fn('sl_w3d4_delta_local')
close<-function(a,b)isTRUE(all.equal(a,b,tolerance=2e-11,check.attributes=FALSE))
cat('W3D4 INDEPENDENT JOINT DELTA REFERENCES\n');flush.console()
for(i in 1:64){
    l<-as.double((seq_len(5)*7L+i*3L)%%19L+1L)/4
    r<-as.double((seq_len(5)*11L+i*5L)%%23L+1L)/3
    M<-cbind(l,r);g<-c(1/(2*sqrt(mean(l))),-1/(2*sqrt(mean(r))))
    expected<-sqrt(max(0,drop(t(g)%*%stats::cov(M)%*%g)/5))
    z<-reduce(l,r,rep('Available',5),5L,if(i%%2L)'Normal'else'StudentT3')
    check(close(z$results$R$value,sqrt(mean(l)))&&close(z$results$S$value,sqrt(mean(r))))
    check(close(z$results$D$value,sqrt(mean(l))-sqrt(mean(r)))&&z$paired_available==5L)
    check(z$results$U$status=='Withheld'&&is.null(z$results$U$value)&&!z$scientific_mcse_authorized)
    check(z$results$U$numerical_preview$status=='NumericalPreviewAvailable'&&close(z$results$U$numerical_preview$value,expected))
    check(z$results$F$status=='Available'&&z$results$F$value==0)
}
z<-delta(c(1,2,3),c(1,2,3),3L,3L)
check(z$status=='NumericalPreviewAvailable'&&z$value==0&&z$observed_zero_variation&&!z$population_zero_variance_established)
check(delta(c(0,0),c(1,2),2L,2L)$status=='NonregularZeroRisk')
check(delta(1.0,2.0,1L,1L)$status=='InsufficientReplications')
check(delta(c(1,NA_real_),c(1,2),2L,2L)$status=='Withheld')
for(scale in c(1e300,1e-300)){
    z<-delta(scale*c(1,2,3),scale*c(2,4,1),3L,3L)
    check(z$status=='NumericalPreviewAvailable'&&is.finite(z$value)&&z$value>0)
}
cat('W3D4 EXHAUSTIVE FAILURE AND REFERENCE CONTROLS\n');flush.console()
states0<-c('Pending','Unresolved','TerminalScientificFailure','Available')
gr<-expand.grid(rep(list(states0),4),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
for(i in seq_len(nrow(gr))){
    st<-unname(as.character(unlist(gr[i,],use.names=FALSE)))
    l<-ifelse(st=='Pending',NA_real_,1.0);r<-ifelse(st=='Available',2.0,NA_real_)
    for(absent in c(FALSE,TRUE)){
        rr<-if(absent)rep(NA_real_,4)else r
        z<-reduce(l,rr,st,4L,'Normal');F<-z$results$F
        check(z$recorded==sum(st!='Pending')&&z$counts$TerminalScientificFailure==sum(st=='TerminalScientificFailure'))
        if(any(st %in% c('Pending','Unresolved')))check(F$status=='Withheld'&&is.null(F$value))
        else check(F$status=='Available'&&F$denominator==4L&&F$value==sum(st=='TerminalScientificFailure')/4)
        if(all(st=='Available')&&!absent)check(z$results$D$status=='Available'&&close(z$results$D$value,1-sqrt(2)))
        else check(z$results$D$status=='Withheld'&&is.null(z$results$D$value))
    }
}
err(reduce(c(1,1),c(1,1),c('Pending','Available'),2L,'Normal'))
err(reduce(c(1,1),c(1,1),c('TerminalScientificFailure','Available'),2L,'Normal'))
err(reduce(c(1,NaN),c(1,1),rep('Available',2),2L,'Normal'))
cat('W3D4 SOURCE-BOUND SUPPLIED COHORTS\n');flush.console()
make<-function(i,j){
    n<-p$scenarios[[i]]$count;x<-seq(-2,2,length.out=n);b<-as.double(p$scenarios[[i]]$design[['β']]$literal)
    e<-sin(seq_len(n)*(1.2+.11*j))+.1*cos(seq_len(n)*.3)
    if(p$scenarios[[i]]$error_law$kind=='StudentT3')e[c(2L,n-1L)]<-c(5+j,-4)
    list(x=x,y=b*x+e)
}
run<-function(i,slots,obs,src=s)fn('sl_w3d4_supplied')(src,profile,'wave3','r1',registry,
    fn('sl_w3d1_contracts')(src,profile,'wave3','r1')$scenarios[[i]]$id,slots,obs)
for(i in c(1L,2L,7L,8L)){
    obs<-lapply(1:3,function(j)make(i,j));q<-run(i,3:1,rev(obs));z<-q$row
    b<-as.double(p$scenarios[[i]]$design[['β']]$literal)
    L<-t(vapply(obs,function(a){
        d<-data.frame(x=a$x,y=a$y);f<-stats::lm(y~x,data=d);r<-MASS::rlm(y~x,data=d)
        stopifnot(isTRUE(r$converged));c((coef(f)[['x']]-b)^2,(coef(r)[['x']]-b)^2)
    },numeric(2)))
    g<-c(1/(2*sqrt(mean(L[,1]))),-1/(2*sqrt(mean(L[,2]))))
    expected<-sqrt(max(0,drop(t(g)%*%stats::cov(L)%*%g)/3))
    check(identical(q$identity$replicates,1:3)&&identical(q$snapshot_id,hash(q$identity))&&!q$scientific_admission)
    check(close(z$results[[1]]$value,sqrt(mean(L[,1])))&&close(z$results[[2]]$value,sqrt(mean(L[,2]))))
    check(close(z$results[[3]]$value,sqrt(mean(L[,1]))-sqrt(mean(L[,2])))&&z$results[[5]]$value==0)
    check(is.null(z$results[[4]]$value)&&close(z$results[[4]]$numerical_preview$value,expected))
    for(j in 1:3){
        a<-q$receipts[[j]];c0<-a$contribution
        check(identical(a$contribution_sha256,hash(c0))&&identical(c0$method_sha256,hash(a$method$record))&&c0$paired)
        check(identical(c0$observation_sha256,a$method$record$observation_sha256)&&identical(c0$unit$replicate,as.integer(j)))
        check(close(vapply(c0$contributions,function(v)decode(v$squared_error_bits),numeric(1)),L[j,]))
    }
    cat('W3D4 SCENARIO:',i,'RMSE',z$results[[1]]$value,z$results[[2]]$value,'difference',z$results[[3]]$value,'numerical preview',z$results[[4]]$numerical_preview$value,'scientific MCSE withheld\n')
    if(i==1L){
        audit<-function(a)fn('sl_w3d4_check')(a,s,profile,'wave3','r1',registry,p$scenarios[[i]]$id,1:3,obs)
        check(audit(q));bad<-q;bad$row$results[[4]]$value<-0;err(audit(bad))
        partial<-run(i,1:2,obs[1:2]);check(partial$row$recorded==2L&&partial$row$results[[3]]$status=='Withheld'&&partial$row$results[[5]]$status=='Withheld')
        badobs<-obs;badobs[[1]]$x[]<-1;f<-run(i,1:3,badobs)
        check(f$row$results[[5]]$status=='Available'&&close(f$row$results[[5]]$value,1/3)&&f$row$results[[3]]$status=='Withheld')
        err(run(i,c(1L,1L),obs[1:2]))
        nx<-charToRaw(enc2utf8(sub('[0, 0.5, 1]','[0.1, 0.5, 1]',rawToChar(s),fixed=TRUE)))
        nr<-run(i,1:3,obs,nx)
        check(nr$row$results[[5]]$value==0&&nr$row$results[[3]]$status=='Withheld'&&all(vapply(nr$receipts,function(a)a$contribution$reference$status=='ReferenceUnavailable',logical(1))))
    }
}
check(identical(before,seed())&&identical(kind,RNGkind()))
cat('W3D4 INHERITED W2F3 FAILURE REGRESSION\n');flush.console()
status<-system2(file.path(R.home('bin'),'Rscript'),c('--vanilla',shQuote(file.path(root,'w2f3-verify_native.R')),shQuote(root),shQuote(normalizePath(args[2]))))
check(identical(status,0L)||identical(status,0))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W3D4 SCOPED NATIVE PAIRED REGRESSION PERFORMANCE PASS; %d assertions; 64 joint covariance references, 512 failure/reference configurations, twelve supplied paired datasets, four cohort references, strict replay and inherited W2F3; scientific MCSE withheld; no registered fitting or production campaign\n',k))
