args <- commandArgs(TRUE)
stopifnot(length(args) %in% c(2L,3L))
library(SimLang,lib.loc=normalizePath(args[[2L]]))
preflight <- length(args)==3L && identical(args[[3L]],'preflight')
stopifnot(length(args)==2L || preflight)
ns <- asNamespace('SimLang')
fn <- function(n)get(n,ns)
profile <- fn('sl_installed_profile')()
key <- fn('sl_i3_path')
canonical <- fn('sl_i3_canonical')
counts <- setNames(integer(6L),paste0('S',1:6))
check <- function(g,ok,context=NULL) {
    counts[[g]] <<- counts[[g]]+1L
    if(!isTRUE(ok))stop(sprintf('RC2S %s assertion %d failed: %s %s',g,counts[[g]],
        paste(deparse(substitute(ok)),collapse=' '),paste(context,collapse=' ')),call.=FALSE)
}
eval_src <- function(expr,env=list(),store=list(),qualified=TRUE) {
    fn('sl_e4_core')(expr,profile,env,store,'native-qualification',rc2=qualified)
}
value <- function(x)fn('sl_c4_values')(x$outcome)
reference <- function(g,expr,want,domain=NULL,shape=NULL,exact=FALSE) {
    r <- eval_src(expr)
    check(g,identical(r$status,'Available'),c(expr,r$outcome$code,r$outcome$reasons[[1L]]$code))
    got <- value(r)
    check(g,length(got)==length(want)&&all(if(exact)got==want else
        abs(got-want)<=1e-12*pmax(1,abs(want))),expr)
    if(!is.null(domain))check(g,identical(r$outcome$type$domain,domain),expr)
    if(!is.null(shape))check(g,identical(r$outcome$payload$shape,as.list(shape)),expr)
    check(g,length(r$element_exactness)==length(want)&&!r$dispatch_authorized&&
        identical(r$scientific_admission,'not_established'),expr)
    invisible(r)
}
reject <- function(g,expr,status,code,env=list(),store=list(),qualified=TRUE) {
    r <- eval_src(expr,env,store,qualified)
    actual <- if(status=='Diagnostic')r$outcome$code else r$outcome$reasons[[1L]]$code
    check(g,identical(r$status,status)&&identical(actual,code),c(expr,r$status,actual,r$outcome$context$message))
    invisible(r)
}
err <- function(g,expr,code) {
    e <- tryCatch(force(expr),error=identity)
    check(g,inherits(e,'error')&&identical(e$code,code),c(e$code,e$message))
}
seed <- function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))
    get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL
seed_before <- seed()
kind_before <- RNGkind()

.rc2s_compute <- new.env(parent=emptyenv())
tracked <- c('sl_rc2_sample_local','sl_5b_step','sl_rc2_fit_from_state_local',
    'sl_rc2_law_query_local','sl_rc2_variance_local','sl_rc2_linear_local','sl_rc2_transform_local')
for(name in tracked){
    .rc2s_compute[[name]] <- 0L
    tracer <- substitute({
        k <- get('.rc2s_compute',.GlobalEnv)
        k[[entry]] <- k[[entry]]+1L
    },list(entry=name))
    suppressMessages(trace(name,tracer=tracer,where=ns,print=FALSE))
}

# S1: closed, typed scopes and preserved legacy signatures.
scoped <- fn('sl_c2_rc2s_signatures')()
catalog <- fn('sl_c2_catalog')()
legacy <- fn('sl_rc1_registry_local')()
discovery <- sl_capabilities()$operation_realizations
check('S1',length(scoped)==8L&&length(getNamespaceExports('SimLang'))==38L)
check('S1',identical(names(legacy),names(catalog))&&
    identical(names(discovery),c(names(catalog),names(scoped))))
for(k in names(scoped)){
    row <- discovery[[k]]
    check('S1',identical(row$signature,scoped[[k]])&&row$common_probability_expression&&
        !row$common_method_expression&&!row$dispatch_authorized&&!length(row$registered_sampling))
}
mixed <- reference('S1','mean(vector([1,2,3])) + mean(x = Normal(4,1))',6)
check('S1',all(c('mean','population_mean') %in%
    vapply(mixed$static$operations,function(r)r$id,character(1))))
both <- reference('S1','variance(vector([1,2,3])) + variance(x = Normal(0,1))',2)
check('S1',all(c('sample_variance','population_variance') %in%
    vapply(both$static$operations,function(r)r$id,character(1))))
reference('S1','density(x = 0, D = Normal(0,1))',1/sqrt(2*pi))
reference('S1','solve(b = vector([5,11]), A = matrix([[1,2],[3,4]]))',c(1,2))
reject('S1','density(Normal(0,1))','Diagnostic','ARITY')
reject('S1','density(Normal(0,1),0,1)','Diagnostic','ARITY')
reject('S1','density(D = Normal(0,1), x = 0, x = 1)','Diagnostic','DUPLICATE_ARGUMENT')
reject('S1','density(D = Normal(0,1), 0)','Diagnostic','ARGUMENT_ORDER')
reject('S1','mean(D = Normal(0,1))','Diagnostic','ARGUMENT')
reject('S1','stats::density(Normal(0,1),0)','Diagnostic','UNKNOWN_OPERATION')
reject('S1','population_mean(Normal(0,1))','Diagnostic','UNKNOWN_OPERATION')
reject('S1','density(Normal(0,1),0)','Diagnostic','UNKNOWN_OPERATION',qualified=FALSE)
reject('S1','mean(Normal(0,1))','Diagnostic','NUMERIC_TYPE',qualified=FALSE)
shadow <- list(density=fn('sl_c_binding')(fn('sl_c_type')('Real'),authorized=TRUE))
reject('S1','density(Normal(0,1),0)','Diagnostic','CALLABLE_BINDING',shadow)
stale <- mixed$static
stale$operations[[1L]]$revision <- 'stale'
err('S1',fn('sl_rc1_expression_contract_local')(stale,rc2=TRUE),'RC1_REALIZATION')

# S2: analytical law references and representation boundaries.
reference('S2','density(Normal(0,1),0)',1/sqrt(2*pi),'NonnegativeReal')
reference('S2','density(StudentT(1),1)',1/(2*pi),'NonnegativeReal')
reference('S2','density(Uniform(0,0.5),0)',2,'NonnegativeReal')
reference('S2','density(Uniform(0,0.5),0.5)',2)
reference('S2','density(Uniform(0,0.5),1)',0,exact=TRUE)
reference('S2','density(Exponential(2),0)',2)
reference('S2','density(MVNormal(vector([1,2]),matrix([[2,1],[1,2]])),vector([1,2]))',1/(2*pi*sqrt(3)))
reference('S2','mass(Bernoulli(0.25),1)',1/4,'Probability')
reference('S2','mass(Binomial(3,0.5),2)',3/8)
reference('S2','mass(Poisson(2),1)',2*exp(-2))
reference('S2','mass(Poisson(2),1.5)',0,exact=TRUE)
reference('S2','mass(Poisson(0),0)',1,exact=TRUE)
reference('S2','mass(PointMass(2),2)',1,exact=TRUE)
reference('S2','mass(PointMass(2),1)',0,exact=TRUE)
reference('S2','cdf(Bernoulli(0.25),-1)',0,exact=TRUE)
reference('S2','cdf(Bernoulli(0.25),0)',3/4,'Probability')
reference('S2','cdf(Binomial(3,0.5),1.5)',1/2)
reference('S2','cdf(Poisson(2),1.5)',3*exp(-2))
reference('S2','cdf(PointMass(2),1.5)',0,exact=TRUE)
reference('S2','cdf(PointMass(2),2)',1,exact=TRUE)
reference('S2','cdf(Normal(1,4),1)',1/2)
reference('S2','cdf(StudentT(1),1)',3/4)
reference('S2','cdf(Uniform(-1,1),0.5)',3/4)
reference('S2','cdf(Exponential(2),1)',1-exp(-2))
reference('S2','quantile(Bernoulli(0.5),0.5)',0,exact=TRUE)
rounded <- reference('S2','density(Normal(0,0.1),0)',1/sqrt(0.2*pi))
check('S2',identical(rounded$proof$law$evidence$variance$operands[[1L]]$source,'0.1')&&
    identical(rounded$element_exactness,list(FALSE)))
reject('S2','cdf(PointMass(1.0000000000000001),1)','Unavailable','QUERY_BOUNDARY_UNRESOLVED')
reject('S2','mass(PointMass(1.0000000000000001),1)','Unavailable','QUERY_BOUNDARY_UNRESOLVED')
reject('S2','cdf(Binomial(2,0.5),0.99999999999999999)','Unavailable','QUERY_BOUNDARY_UNRESOLVED')
reject('S2','mass(Poisson(2),0.99999999999999999)','Unavailable','QUERY_BOUNDARY_UNRESOLVED')
reject('S2','mass(Binomial(4096,0.5),4096)','Unavailable','NONZERO_UNDERFLOW')
reject('S2','density(Normal(0,1),100)','Unavailable','NONZERO_UNDERFLOW')
reject('S2','density(MVNormal(vector([0,0]),matrix([[1,1],[1,1]])),vector([0,0]))',
    'Diagnostic','SINGULAR_LAW_DENSITY')
reject('S2','cdf(MVNormal(vector([0,0]),matrix([[1,0],[0,1]])),vector([0,0]))',
    'Diagnostic','LAW_CALL_SCOPE')
reject('S2','mass(Uniform(0,1),0)','Diagnostic','LAW_CALL_SCOPE')
reject('S2','density(Poisson(1),1)','Diagnostic','LAW_CALL_SCOPE')
reject('S2','density(MVNormal(vector([0,0]),matrix([[1,0],[0,1]])),vector([0]))',
    'Diagnostic','SHAPE')

# S3: finite moments, complete vector samples and shape/evidence replay.
reference('S3','variance(vector([1,2,3]))',1,'NonnegativeReal')
reference('S3','variance(vector([1,3]))',2)
reference('S3','variance(Uniform(0,2))',1/3)
reference('S3','variance(StudentT(3))',3)
reference('S3','mean(StudentT(1.125))',0)
reference('S3','variance(StudentT(2.25))',9)
reject('S3','mean(StudentT(1))','Diagnostic','MOMENT_NOT_FINITE')
reject('S3','mean(StudentT(0.875))','Diagnostic','MOMENT_NOT_FINITE')
reject('S3','variance(StudentT(2))','Diagnostic','MOMENT_NOT_FINITE')
reject('S3','variance(StudentT(1.875))','Diagnostic','MOMENT_NOT_FINITE')
reject('S3','mean(StudentT(1.0000000000000001))','Unavailable','MOMENT_BOUNDARY_ROUNDING')
reject('S3','variance(StudentT(2.0000000000000001))','Unavailable','MOMENT_BOUNDARY_ROUNDING')
reject('S3','variance(StudentT(1.1 + 1.1))','Unavailable','MOMENT_EXISTENCE_UNRESOLVED')
reject('S3','variance(zero(0))','Diagnostic','SAMPLE_VARIANCE_DOMAIN')
reject('S3','variance(zero(1))','Diagnostic','SAMPLE_VARIANCE_DOMAIN')
check('S3',identical(reference('S3','variance(zero(4096))',0,exact=TRUE)$element_exactness,list(TRUE)))
reject('S3','variance(zero(4097))','Unavailable','REDUCTION_RESOURCE')
reject('S3','variance(vector([0.1,0.1]))','Unavailable','UNRESOLVED_ZERO_VARIANCE')
reject('S3','variance(matrix([[1,2],[3,4]]))','Diagnostic','SAMPLE_VARIANCE_SHAPE')
reference('S3','sd(vector([1,2,3])) + mean(vector([1,2,3]))',3)
fragment <- 'MVNormal(vector([1,-1]),matrix([[1,0.5],[0.5,1]]))'
m <- reference('S3',paste0('mean(',fragment,')'),c(1,-1),'Real',2L)
check('S3',identical(m$element_exactness,list(FALSE,FALSE)))
combo <- reference('S3',paste0('mean(',fragment,')[2]'),-1)
check('S3',any(vapply(combo$trace,function(e)identical(e$event,'statistical_subexpression'),logical(1))))
c0 <- reference('S3',paste0('covariance(',fragment,')'),c(1,.5,.5,1),'Real',c(2L,2L))
check('S3',identical(c0$proof$law$covariance_evidence$rank,2L))
c1 <- reference('S3','covariance(MVNormal(vector([0,0]),matrix([[1,1],[1,1]])))',rep(1,4),'Real',c(2L,2L))
check('S3',identical(c1$proof$law$covariance_evidence$rank,1L))
cz <- reference('S3','covariance(MVNormal(vector([0,0]),matrix([[0,0],[0,0]])))',rep(0,4),'Real',c(2L,2L))
check('S3',identical(cz$proof$law$covariance_evidence$rank,0L)&&
    !length(cz$proof$law$covariance_evidence$factor_bits))
for(df in c(3,4,5)){
    D <- eval_src(sprintf('StudentT(%s)',df))$outcome
    raw4 <- fn('sl_rc2_law_query_local')(D,'fourth_raw_moment')
    check('S3',if(df<=4)identical(raw4$code,'MOMENT_NOT_FINITE')else abs(raw4$value-25)<=1e-12)
}
dims <- function(n)lapply(n,fn('sl_c_dim'))
vtype <- fn('sl_c_type')('Real',dims(2L))
env <- list(Q=fn('sl_c_binding')(vtype,authorized=TRUE))
missing <- fn('sl_e4_input')(fn('sl_a4_absent')(vtype,'sample','PENDING_OPERAND'),vtype)
pending <- reject('S3','variance(Q)','Unavailable','PENDING_OPERAND',env,list(Q=missing))
check('S3',identical(pending$outcome$reasons[[1L]]$formal,'x')&&
    identical(pending$outcome$reasons[[1L]]$source$id,'sample'))
absent_system <- reject('S3','solve(b = Q, A = M)','Unavailable','PENDING_OPERAND',
    c(env,list(M=fn('sl_c_binding')(fn('sl_c_type')('Real',dims(c(2L,2L))),authorized=TRUE))),
    list(Q=missing,M=fn('sl_e4_input')(fn('sl_a4_absent')(
        fn('sl_c_type')('Real',dims(c(2L,2L))),'system','ABSENT_REFERENCE'),
        fn('sl_c_type')('Real',dims(c(2L,2L))))))
check('S3',identical(vapply(absent_system$outcome$reasons,function(z)z$formal,character(1)),c('b','A')))

# S4: vector solve with independent expected vectors and residual conditions.
solve_case <- reference('S4','solve(matrix([[1,2],[3,4]]),vector([5,11]))',c(1,2),'Real',2L)
check('S4',max(abs(matrix(c(1,2,3,4),2L,byrow=TRUE)%*%value(solve_case)-c(5,11)))<=1e-12)
check('S4',fn('sl_a4_unhex')(solve_case$proof$numerical_checks$residual)<=
    fn('sl_a4_unhex')(solve_case$proof$numerical_checks$residual_limit))
reference('S4','solve(matrix([[2,1],[1,1]]),vector([5,3]))',c(2,1),'Real',2L)
reject('S4','solve(matrix([[1,0],[0,1]]),vector([1]))','Diagnostic','SHAPE')
reject('S4','solve(matrix([[1,0],[0,1]]),1)','Diagnostic','LINEAR_SHAPE')
reject('S4','solve(matrix([[1,0],[0,1]]),matrix([[1],[2]]))','Diagnostic','LINEAR_SHAPE')
reject('S4','solve(matrix([[1,0,1],[0,1,0]]),vector([1,2]))','Diagnostic','SHAPE')
reject('S4','solve(matrix([[1,2],[2,4]]),vector([5,3]))','Diagnostic','SINGULAR_SYSTEM')
reject('S4','solve(matrix([[1,1],[1,1+2^-45]]),vector([1,1]))',
    'Unavailable','UNRESOLVED_NONSINGULARITY')
reject('S4','solve(matrix([[1]]),vector([1000000000001]))','Unavailable','LINEAR_RESOURCE')
reject('S4','solve(matrix([[1]]),vector([1e400]))','Unavailable','NONFINITE_REPRESENTATION')
big_types <- list(A=fn('sl_c_type')('Real',dims(c(17L,17L))),b=fn('sl_c_type')('Real',dims(17L)))
big_env <- lapply(big_types,fn('sl_c_binding'),authorized=TRUE)
big_store <- list(
    A=fn('sl_e4_input')(fn('sl_a4_realize')(big_types$A,as.list(as.double(diag(17))),
        'native','large-matrix',c(17L,17L)),big_types$A),
    b=fn('sl_e4_input')(fn('sl_a4_realize')(big_types$b,as.list(rep(1,17L)),
        'native','large-rhs',17L),big_types$b))
reject('S4','solve(A,b)','Unavailable','LINEAR_RESOURCE',big_env,big_store)
reject('S4','covariance_factor(matrix([[1,1],[1,1]]))','Diagnostic','UNKNOWN_OPERATION')
for(shape in list(c(0L,0L),c(2L,0L))){
    t <- fn('sl_c_type')('Real',dims(shape))
    a <- fn('sl_a4_realize')(t,list(),'native','empty-matrix',shape)
    check('S4',identical(a$payload$shape,as.list(shape))&&!length(a$payload$items)&&
        identical(fn('sl_a4_check_available')(a,t),a))
    if(shape[[1L]]==0L){
        bt <- fn('sl_c_type')('Real',dims(0L))
        b <- fn('sl_a4_realize')(bt,list(),'native','empty-rhs',0L)
        reject('S4','solve(A,b)','Unavailable','LINEAR_RESOURCE',
            list(A=fn('sl_c_binding')(t,authorized=TRUE),b=fn('sl_c_binding')(bt,authorized=TRUE)),
            list(A=fn('sl_e4_input')(a,t),b=fn('sl_e4_input')(b,bt)))
    }
}

# S5: one installed deterministic unit plus independent source/receipt checks.
libref <- system.file('library-reference','SimLang-Standard-Library-Reference.md',package='SimLang',mustWork=TRUE)
lines <- readLines(libref,warn=FALSE)
open <- which(lines=='```simlang')
check('S5',length(open)==1L)
end <- which(lines=='```'&seq_along(lines)>open)[1L]
examples <- lines[seq.int(open+1L,end-1L)]
expected <- list(2,1/2,1,6,1,3,c(1,-1),rep(1,4),c(2,1))
check('S5',length(examples)==length(expected))
for(i in seq_along(examples))reference('S5',examples[[i]],expected[[i]])

src <- sl_read(system.file('examples','rc2s','callables.siml',package='SimLang',mustWork=TRUE))
namespace <- 'rc2s-qualification'
revision <- 'approved-r1'
cap <- 'common_probability'
strict <- list(secret=fn('sl_c_binding')(fn('sl_c_type')('Real'),authorized=FALSE))
reject('S5','false and cdf(PointMass(secret),0) > 0','Diagnostic','UNAUTHORIZED_NAME',strict)
private <- sub('X ~ PointMass(2) : n','secret = 2\n        X ~ PointMass(2) : n',rawToChar(src),fixed=TRUE)
private <- charToRaw(enc2utf8(sub('mean(X) + sol[1]','mean(PointMass(secret))',private,fixed=TRUE)))
err('S5',sl_compile(private,namespace,revision,capability=cap),'TEMPLATE_BODY_REFERENCE')
verified <- sl_compile(src,namespace,revision,capability=cap)
check('S5',!verified$dispatch_authorized&&!verified$scientific_admission&&!verified$runnable)
v <- sl_validate(src,namespace,revision,cap)
check('S5',identical(v$status,'ProspectivePlanValidated')&&!v$dispatch_authorized&&!v$scientific_admission,v$status)
evidence <- file.path(getwd(),'rc2s-evidence')
dir.create(evidence,showWarnings=FALSE)
store <- 'results/rc2s-callables'
label <- 'rc2s-callables'
ledger <- file.path(evidence,'ledger')
inputs <- list(src,NULL,NULL,namespace,revision,cap,store,label,ledger)
life <- fn('sl_rc2_lifecycle_local')(src,namespace,revision,store=store,snapshot_label=label)
plan <- life$context$plan
check('S5',identical(plan$identity$declared_units,1L)&&!plan$dispatch_authorized)
planned <- plan$identity$typed_dependencies[[1L]]$methods[[1L]]$realizations$sol
proof_key <- planned[[which(vapply(planned,function(r)identical(r$signature$id,'solve'),logical(1)))]]$key
check('S5',identical(proof_key$id,key('call','solve')))
check('S5',identical(fn('sl_reg_get')(verified$ir$rho,proof_key,'operation')$payload,
    scoped[[key('call','solve')]]))
units <- 0L
if(!preflight){
    check('S5',identical(do.call(sl_execute,c(inputs,action='start'))$recorded,0L))
    execution <- do.call(sl_execute,c(inputs,action='run',list(slots=0L)))
    check('S5',identical(execution$recorded,1L),capture.output(str(execution)))
    state <- fn('sl_c5_event_scan_local')(ledger,plan,life$header,life$validator)
    terminal <- state$terminal[[1L]]
    receipt <- terminal$record
    sample <- receipt$observation$record$records$X$sample
    check('S5',identical(sample$count,4L)&&identical(sample$primitive_steps,0L)&&
        !length(sample$numerators)&&identical(sample$start,sample$cursor))
    method <- receipt$methods[[1L]]
    point <- method$outputs$point$record$result
    check('S5',identical(method$admission$point$status,'Admitted')&&abs(value(point)-4)<1e-12)
    lookup <- Filter(function(e)is.list(e$details$proof)&&identical(e$details$proof$kind,'rc2s_call'),point$trace)
    check('S5',length(lookup)==1L&&identical(lookup[[1L]]$details$proof$key,canonical(proof_key)))
    report <- do.call(sl_report,inputs)
    bias <- report$rows[[1L]]$cells$Bias
    check('S5',identical(report$identity$prefix_tip,state$tip)&&
        identical(bias$status,'Available')&&identical(bias$denominator,1L)&&abs(bias$value)<1e-12)
    forged <- terminal
    forged$record$observation$record$producer$id <- 'numerically-equal-wrong-producer'
    forged$record$observation$sha256 <- fn('sl_w1e4_hash')(forged$record$observation$record)
    forged$sha256 <- fn('sl_w1e4_hash')(forged$record)
    err('S5',fn('sl_rc2_receipt_check_local')(life$context,0L,forged),'RC2_RECEIPT_CUSTODY')
    stale_inputs <- inputs
    stale_inputs[[5L]] <- 'stale-r2'
    err('S5',do.call(sl_report,stale_inputs),'LEDGER_HEADER')
    saveRDS(list(plan=plan,report=report,terminal=terminal),file.path(evidence,'installed-example.rds'))
    units <- 1L
}

# S6: no new stochastic data or fitting, and no touch to the ambient RNG.
check('S6',identical(seed_before,seed())&&identical(kind_before,RNGkind()))
check('S6',identical(.rc2s_compute$sl_rc2_sample_local,units)&&
    .rc2s_compute$sl_5b_step==0L&&.rc2s_compute$sl_rc2_fit_from_state_local==0L&&
    identical(.rc2s_compute$sl_rc2_transform_local,4L*units),
    paste(capture.output(print(as.list(.rc2s_compute))),collapse=' '))
accounting <- data.frame(
    logical_deterministic_units=units,new_stochastic_units=0L,prior_rc2_units_regenerated=0L,
    generator_calls=.rc2s_compute$sl_rc2_sample_local,primitive_transitions=.rc2s_compute$sl_5b_step,
    fits=.rc2s_compute$sl_rc2_fit_from_state_local,draw_transforms=.rc2s_compute$sl_rc2_transform_local,
    law_queries=.rc2s_compute$sl_rc2_law_query_local,sample_variances=.rc2s_compute$sl_rc2_variance_local,
    linear_solves=.rc2s_compute$sl_rc2_linear_local,replays=0L,retries=0L)
write.table(accounting,file.path(evidence,'computation.tsv'),row.names=FALSE,sep='\t',quote=FALSE)
for(n in names(counts))cat(sprintf('RC2S %s %s PASS; %d focused assertions\n',
    n,if(preflight)'PREFLIGHT'else'NATIVE',counts[[n]]))
print(accounting,row.names=FALSE)
