args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
s<-sl_read(file.path(root,'wave4','PrecisionStudy.study.siml'))
sr<-read.delim(file.path(root,'wave4','SOURCE_REGISTER.tsv'),colClasses='character',check.names=FALSE)
sha<-function(x)digest::digest(x,algo='sha256',serialize=FALSE)
check(identical(sha(s),sr$sha256[sr$program=='PrecisionStudy'&sr$kind=='study']))
compile<-function(s)fn('sl_w4c2_contract')(s,profile,'wave4','r1')
p<-compile(s);pr<-fn('sl_w4c2_procedure')();hash<-fn('sl_w1e4_hash')
counts<-fn('sl_w4c2_counts_local')
check(identical(p$identity$source_sha256,sha(s))&&identical(p$contract_id,hash(p$identity))&&length(p$identity$rows)==6L)
check(!p$stopping_authorized&&!p$scientific_admission&&!p$dispatch_authorized)
check(identical(pr$looks,as.list(seq.int(1000L,100000L,1000L)))&&pr$grid_denominator==10000L&&pr$width_goal_ticks==100L)
# Exact positive Taylor terms at 3 imply exp(3)>16, exp(9)>4096.
check(sum(c(1,3,9/2,27/6,81/24))>16&&200/4096<.05)
for(r in p$identity$rows)check(identical(r$procedure,pr)&&!r$scientific_admission&&!r$stopped_mean_unbiasedness_established&&!r$stopped_fixed_time_mcse_is_valid)
cat('W4C2 INDEPENDENT REAL-VALUED INVERSION AND GRID REFERENCES\n');flush.console()
# Independent unscaled inversion, monotone sign on each side of the sample
# proportion; root reference is empirical, exact grid checks below govern.
rootref<-function(N,K){
    # At a boundary the sample proportion itself is a trivial root.
    # Use the nontrivial analytic endpoint instead of a root solver
    # whose bracket starts at that trivial root.
    if(K==0L)return(c(0,24/(N+18)))
    if(K==N)return(c(1-24/(N+18),1))
    a<-K/N;f<-function(p)N*(a-p)^2-18*p*(1-p)-6*abs(a-p)
    lo<-if(f(0)<=0)0 else uniroot(f,c(0,a),tol=1e-13)$root
    hi<-if(f(1)<=0)1 else uniroot(f,c(a,1),tol=1e-13)$root
    c(lo,hi)
}
total<-0L
for(N in seq.int(1000L,100000L,1000L)){
    for(K in unique(as.integer(c(0,1,N*.01,N*.05,N*.23,N*.5,N*.77,N*.95,N*.99,N-1,N)))){
        z<-counts(N,K);v<-rootref(N,K);D<-z$denominator
        check(z$lower_preview<=v[1]+1e-10&&z$upper_preview>=v[2]-1e-10)
        check(v[1]-z$lower_preview<=1/D+1e-10&&z$upper_preview-v[2]<=1/D+1e-10)
        check(z$lower_tick<=z$first_accepted_tick&&z$first_accepted_tick<=z$last_accepted_tick&&z$last_accepted_tick<=z$upper_tick)
        check(z$width_ticks==z$upper_tick-z$lower_tick&&identical(z$attained,z$width_ticks<=100L)&&!z$scientific_admission)
        w<-counts(N,N-K);check(z$lower_tick==D-w$upper_tick&&z$upper_tick==D-w$lower_tick)
        total<-total+1L
    }
}
# Independently derived exact rational boundary endpoints at every look.
# The outward grid point is strictly outside the nontrivial root, even
# if the root itself is on the grid. Both Bernoulli boundaries tested.
for(N in seq.int(1000L,100000L,1000L)){
    last<-240000L %/% (N+18L);upper<-last+1L
    a<-counts(N,0L);b<-counts(N,N)
    check(a$lower_tick==0L&&a$last_accepted_tick==last&&a$upper_tick==upper)
    check(b$upper_tick==10000L&&b$first_accepted_tick==10000L-last&&b$lower_tick==10000L-upper)
}
# Full exact-grid reference using original inequality after multiplying
# denominators and cancelling 1000; the expression below rearranges terms.
for(N in c(1000L,17000L,53000L,100000L)){
    for(K in as.integer(c(0,1,N*.05,N*.5,N*.95,N-1,N))){
        z<-counts(N,K);j<-0:10000;m<-N/1000;d<-10*K-m*j
        good<-j[1000*(d*d-60*abs(d))<=18*m*j*(10000-j)]
        check(z$first_accepted_tick==min(good)&&z$last_accepted_tick==max(good))
        check(z$lower_tick==max(0L,min(good)-1L)&&z$upper_tick==min(10000L,max(good)+1L))
    }
}
# Exact threshold checks on realistic count paths, including equality.
first<-function(prob){
    out<-lapply(pr$looks,function(N)counts(N,as.integer(round(prob*N))))
    v<-vapply(out,function(z)z$attained,logical(1));idx<-which(v)
    if(length(idx))out[[idx[1L]]]else tail(out,1)[[1L]]
}
cat('W4C2 ATTAINABLE WIDTH ANALYSIS (DETERMINISTIC COUNTS, NOT SIMULATIONS)\n')
for(prob in c(0,.05,.5,.95,1)){
    a<-first(prob)
    check(identical(a$attained,a$width_ticks<=100L))
    if(prob==.5)check(a$N==100000L&&!a$attained)else check(a$attained)
    cat('W4C2 PATH:',prob,'N',a$N,'width ticks',a$width_ticks,'attained',a$attained,'\n')
}
# Find an exact grid equality and its adjacent decisions by scanning counts
# only near a boundary at a fixed look. No stochastic computation.
eq<-NULL
for(N in c(30000L,40000L,50000L,100000L)){
    for(K in seq.int(as.integer(.85*N),as.integer(.99*N))){
        z<-counts(N,K);if(z$width_ticks==100L){eq<-z;break}
    }
    if(!is.null(eq))break
}
check(!is.null(eq)&&eq$attained&&eq$width_ticks==100L)
cat('W4C2 EQUALITY:',eq$N,eq$K,eq$width_ticks,'\n')
sid<-p$identity$rows[[1]]$scenario
evaluate<-function(N,K,contract=p,scenario=sid)fn('sl_w4c2_evaluate')(contract,s,profile,'wave4','r1',scenario,N,K)
z<-evaluate(1000L,950L)
check(identical(z$look_id,hash(z$identity))&&identical(z$identity$set,counts(1000L,950L))&&!z$stopping_authorized&&!z$scientific_admission)
check(identical(z$identity$point_evaluation,p$identity$rows[[1]]$point_evaluation))
err(evaluate(999L,950L));err(evaluate(1001L,950L));err(evaluate(1000L,1001L));err(evaluate(1000L,-1L));err(evaluate(1000L,950.5))
err(evaluate(1000L,950L,scenario='unknown'))
bad<-p;bad$identity$rows[[1]]$procedure$exponent<-8L;bad$contract_id<-hash(bad$identity);err(evaluate(1000L,950L,bad))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf('W4C2 SCOPED NATIVE FINITE-LOOK CONFIDENCE SET PASS; %d assertions; %d independent root reference cases, exact rational grid decisions, simultaneous conditional iid guarantee at 100 prescribed looks, attainable-width and equality controls; no scientific stopping or unconditional admission\n',k,total))
