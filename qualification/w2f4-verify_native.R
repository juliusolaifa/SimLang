args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace('SimLang'));profile<-fn('sl_installed_profile')()
original<-sl_read(file.path(root,'wave2','FailureAware.study.siml'));txt<-rawToChar(original);Encoding(txt)<-'UTF-8'
src<-charToRaw(enc2utf8(sub('replicates = 2000','replicates = 2',txt,fixed=TRUE)))
make<-function(s=src)fn('sl_w2f2_plan')(s,profile,'wave2','r1')
run<-function(p,slots,s=src)fn('sl_w2f2_execute')(p,s,profile,'wave2','r1',slots)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('Assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
err<-function(x)check(inherits(tryCatch(force(x),error=function(e)e),'error'))
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind();decode<-fn('sl_a4_unhex');hash<-fn('sl_w1e4_hash')
close<-function(x,y)isTRUE(all.equal(x,y,tolerance=2e-12,check.attributes=FALSE))
full<-make(original);check(full$identity$declared_units==12000L&&full$identity$config$capacity==12000L)
p<-make();check(p$identity$declared_units==12L&&p$identity$config$capacity==12L)
check(!p$aggregation_authorized&&!p$dispatch_authorized)
reference<-function(){
    kind<-RNGkind();prior<-seed()
    on.exit({do.call(RNGkind,as.list(kind));if(is.null(prior)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',prior,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-get('.Random.seed',.GlobalEnv)
    grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE);out<-vector('list',12L)
    for(i in seq_len(12L)){
        j<-(i-1L)%/%2L+1L;n<-grid$n[j];mu<-grid$mu[j]
        assign('.Random.seed',s,.GlobalEnv);u<-runif(2L*n)
        x<-mu+2*sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)])
        s<-parallel::nextRNGStream(s);a<-mean(x);b<-sd(x);q<-qt(.975,n-1)
        out[[i]]<-list(x=x,mean=a,sd=b,q=q,ci=a+c(-1,1)*q*b/sqrt(n))
    };out
}
ref<-reference();check(identical(prior,seed())&&identical(kind,RNGkind()))
static<-fn('sl_w2f1_contracts')(src,profile,'wave2','r1')
hex<-fn('sl_a4_hex');val<-function(a)fn('sl_c4_items')(a$outcome)[[1L]]
grid<-expand.grid(mu=c(0,1),n=c(20,50,100),KEEP.OUT.ATTRS=FALSE)
paired<-function(p,slots,s=src)fn('sl_w2f4_run')(p,s,profile,'wave2','r1',slots)
cat('W2F4 INDEPENDENT JOINTLY AVAILABLE REFERENCES\n');flush.console()
r<-paired(p,11:0)
check(r$status=='JointRosterClassified'&&!r$ideal_law_exactness&&!r$dispatch_authorized)
check(identical(r$snapshot_id,hash(r$identity))&&identical(r$identity$base_snapshot_id,r$performance$snapshot_id))
for(i in seq_len(6L)){
    a<-r$rows[[i]];b<-r$performance$rows[[i]];s<-static$scenarios[[i]];ix<-(2L*i-1L):(2L*i)
    success<-vapply(ref[ix],function(q)q$sd>=2,logical(1))
    covered<-vapply(ref[ix],function(q)q$ci[1]<=grid$mu[i]&&grid$mu[i]<=q$ci[2],logical(1))
    A<-sum(success);K<-sum(success&covered)
    check(a$declared==2L&&a$recorded==2L&&a$jointly_available==A&&a$known_excluded==2L-A&&a$unknown==0L)
    check(identical(a$left_states,ifelse(covered,'Covered','Uncovered'))&&identical(a$right_states,b$states))
    check(identical(a$contract,s$evaluations[[6]])&&identical(a$target,s$truth$identity)&&identical(a$base_snapshot_id,r$performance$snapshot_id))
    check(a$access$status=='authorized'&&!a$access$oracle)
    check(if(A>0L)a$status=='Available'&&a$value==0&&a$denominator==A&&a$left_coverage==K/A&&a$right_coverage==K/A else a$status=='UndefinedEmptyCohort'&&is.null(a$value)&&is.null(a$denominator))
    check(if(A>0L)identical(a$joint_counts,list(n00=A-K,n01=0L,n10=0L,n11=K))else is.null(a$joint_counts))
    check(a$ideal_model_reference$value==0&&b$terminal_failure==2L-A&&b$covered==K)
    cat('W2F4 REDUCED SCENARIO:',grid$n[i],grid$mu[i],A,a$status,if(is.null(a$value))'NA'else a$value,'\n')
}
check(sum(vapply(r$rows,function(a)a$jointly_available,integer(1)))==5L)
cat('W2F4 INCOMPLETE AND REFERENCE CONTROLS\n');flush.console()
z<-paired(p,c(2L,0L,1L))
check(z$status=='JointRosterIncomplete'&&z$rows[[1]]$status=='UndefinedEmptyCohort'&&z$rows[[2]]$status=='Withheld'&&z$rows[[2]]$unknown==1L)
check(is.null(z$rows[[2]]$value)&&is.null(z$rows[[2]]$denominator)&&is.null(z$rows[[2]]$joint_counts))
check(identical(z,paired(p,0:2)))
check(fn('sl_w2f4_check')(z,p,src,profile,'wave2','r1',0:2))
orig<-paired(full,11999L,original)
check(orig$performance$declared==12000L&&orig$performance$recorded==1L&&orig$status=='JointRosterIncomplete'&&all(vapply(orig$rows,function(a)is.null(a$value),logical(1))))
bad<-z;bad$rows[[2]]$value<-0;bad$identity$rows_sha256<-hash(bad$rows);bad$snapshot_id<-hash(bad$identity);err(fn('sl_w2f4_check')(bad,p,src,profile,'wave2','r1',0:2))
bad<-z;bad$rows[[1]]$contract$ports<-rev(bad$rows[[1]]$contract$ports);err(fn('sl_w2f4_check')(bad,p,src,profile,'wave2','r1',0:2))
err(paired(p,c(0L,0L)));err(paired(p,12L))
nonexact<-charToRaw(enc2utf8(sub('[0, 1]','[0, 0.1]',rawToChar(src),fixed=TRUE)))
np<-make(nonexact);nr<-paired(np,2:3,nonexact);a<-nr$rows[[2]]
check(a$status=='UndefinedEmptyCohort'&&a$jointly_available==0L&&a$known_excluded==2L&&is.null(a$value))
cat('W2F4 EXHAUSTIVE JOINT CLASSIFICATION AND PAIRED TABLE REFERENCES\n');flush.console()
reduce<-fn('sl_w2f4_pair_local')
labels<-c('Unresolved','TerminalScientificFailure','ValidReferenceUnavailable','Covered','Uncovered')
pairs<-rbind(data.frame(l='Pending',r='Pending'),expand.grid(l=labels,r=labels,stringsAsFactors=FALSE))
for(i in seq_len(nrow(pairs)))for(j in seq_len(nrow(pairs))){
    l<-pairs$l[c(i,j)];rr<-pairs$r[c(i,j)];a<-reduce(l,rr,2L)
    # Independently enumerate possible availability flags per operand.
    possibilities<-function(s)if(s %in% c('Covered','Uncovered'))TRUE else if(s %in% c('TerminalScientificFailure','ValidReferenceUnavailable'))FALSE else c(FALSE,TRUE)
    joint<-lapply(seq_len(2L),function(k)unique(as.vector(outer(possibilities(l[k]),possibilities(rr[k]),'&'))))
    known<-vapply(joint,function(x)length(x)==1L,logical(1))
    use<-vapply(joint,function(x)identical(x,TRUE),logical(1))
    A<-sum(use)
    check(a$jointly_available==A&&a$unknown==sum(!known)&&a$known_excluded==sum(known&!use))
    if(any(!known)){
        check(a$status=='Withheld'&&is.null(a$value)&&is.null(a$denominator))
    }else if(A==0L){
        check(a$status=='UndefinedEmptyCohort'&&is.null(a$value)&&is.null(a$denominator))
    }else{
        lv<-as.integer(l[use]=='Covered');rv<-as.integer(rr[use]=='Covered')
        tab<-table(factor(lv,levels=0:1),factor(rv,levels=0:1))
        check(a$status=='Available'&&a$denominator==A&&a$value==mean(lv-rv)&&a$left_coverage==mean(lv)&&a$right_coverage==mean(rv))
        check(identical(unlist(a$joint_counts,use.names=FALSE),as.integer(t(tab))))
    }
}
# Opposite signs and distinct marginals: common-cohort computation, not
# subtraction of two separately conditioned means.
a<-reduce(c('Covered','Uncovered','Covered'),c('Uncovered','TerminalScientificFailure','ValidReferenceUnavailable'),3L)
check(a$value==1&&a$left_coverage==1&&a$right_coverage==0&&a$denominator==1L)
a<-reduce(c('Uncovered','Covered'),c('Covered','Unresolved'),2L)
check(a$status=='Withheld'&&a$jointly_available==1L)
a<-reduce(c('Uncovered','ValidReferenceUnavailable'),c('Covered','Unresolved'),2L)
check(a$status=='Available'&&a$value==-1&&a$denominator==1L)
err(reduce(c('Pending','Covered'),c('Covered','Covered'),2L));err(reduce('Bogus','Covered',1L))
err(fn('sl_w2f4_state_local')('TerminalScientificFailure',0L));err(fn('sl_w2f4_state_local')('Valid',2L))
check(identical(prior,seed())&&identical(kind,RNGkind()))
cat(sprintf('W2F4 SCOPED NATIVE JOINTLY AVAILABLE PAIRED PERFORMANCE PASS; %d assertions; twelve actual reduced units, six scenario references, 676 exhaustive paired state configurations, common cohort counts, missing reference and strict replay; no full campaign or durable ledger\n',k))
