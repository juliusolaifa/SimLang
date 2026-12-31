source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
dir.create(file.path(out,"controls"),showWarnings=FALSE)
for(n in c("sl_execute","sl_m1_execute_local","sl_rc2_unit_local","sl_rc2_generator_local",
    "sl_rc2_sample_local","sl_5b_step","sl_rc2_fit_from_state_local"))
    suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote(stop("A2_STATIC_DISPATCH_FORBIDDEN"))))
seed0 <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
kind0 <- RNGkind()
receipt <- list()
rows <- list()
enter <- function(id,layer,observed,expected,message="",file=NULL,data=NULL) {
    rows[[length(rows)+1L]] <<- data.frame(id,layer,observed,expected=paste(expected,collapse=" | "),passed=observed%in%expected,
       message,file=if(is.null(file))""else basename(file),stringsAsFactors=FALSE)
    receipt[[id]] <<- data
    cat(id,"|",layer,"|",observed,"|",message,"\n")
}
policy <- function(s,u,obs,elem,prim,per,methods=u,shared=0)
    list(max_scenarios=s,max_units=u,max_streams=u,max_elements_per_unit=per,max_observations=obs,
        max_elements=elem,max_primitives=prim,max_methods=methods,max_shared=shared,
        max_fits=0,max_attempts=1,reserve_units=0)
auth <- policy(8,32,1120,2800,5600,150,96,32)
saveRDS(auth,file.path(out,"A2_REQUESTED_RESOURCE_ENVELOPE.rds"))
fixed <- policy(1,4,16,32,128,8,4)
fixed_two <- policy(1,4,16,32,128,8,8)
fixed_scalar <- policy(1,4,16,16,32,4,8,4)
src <- file.path(fixtures,"A2_MultivariateEstimatorComparison.siml")
r <- function(file)sl_read(file)
s <- function(file)rawToChar(r(file))
replace <- function(x,a,b){
    stopifnot(grepl(a,x,fixed=TRUE))
    sub(a,b,x,fixed=TRUE)
}
fixture <- function(name,text) {
    p <- file.path(out,"controls",paste0(name,".siml"))
    writeBin(charToRaw(enc2utf8(text)),p)
    p
}
validate <- function(id,file,resources,expected) {
    v <- sl_validate(r(file),"a2-multivariate","r1","common_probability",resources=resources)
    a <- if(length(v$diagnostics))v$diagnostics[[1L]]else NULL
    enter(id,"public prospective validation",if(is.null(a))v$status else a$code,expected,
        if(is.null(a))"dispatch_authorized=FALSE"else a$message,file,v)
    if(v$status=="ProspectivePlanValidated") stopifnot(!v$contract$dispatch_authorized,
        !v$contract$registered_state_realized,identical(v$contract$scientific_admission,FALSE))
    invisible(v)
}
parse <- sl_parse_source(r(src))
stopifnot(parse$mode=="module",length(parse$tree$declarations)==6L)
enter("A2_PARSE","public parse","Parsed","Parsed","One study with three definitions and embedded requests",src,parse)
# Check the exact native design through the existing design-only normalization.
design <- f("sl_c13a_resolve")(r(src),profile,"a2-multivariate","r1",
    "A2MultivariateEstimatorComparison",kind="inline",max_rows=8L)
assignments <- design$assignments
stopifnot(length(assignments)==8L,identical(unlist(design$public_requested),c("n","p")))
table_design <- do.call(rbind,lapply(assignments,function(row) {
    x<-vapply(row[c("n","p","rho")],function(d)as.numeric(d$literal),numeric(1))
    as.data.frame(as.list(x))
}))
stopifnot(nrow(unique(table_design))==8L,identical(sort(unique(table_design$n)),c(20,50)),
    identical(sort(unique(table_design$p)),c(2,3)),identical(sort(unique(table_design$rho)),c(0,0.6)))
write.table(cbind(native_scenario_id=names(assignments),table_design),file.path(out,"NATIVE_DESIGN.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
enter("A2_DESIGN","native design normalization","8CartesianRows","8CartesianRows",
    paste(design$public_requested,collapse=","),src,design)
compile <- tryCatch(sl_compile(r(src),"a2-multivariate","r1",capability="common_probability"),error=identity)
enter("A2_COMPILE","public compile",if(inherits(compile,"error"))compile$code else "Compiled",
    "Compiled",if(inherits(compile,"error"))conditionMessage(compile)else "",src,compile)
prospective <- validate("A2_PROSPECTIVE",src,auth,"ProspectivePlanValidated")

structured <- s(file.path(root,"qualification/rc1/structured.siml"))
v <- validate("CONTROL_STRUCTURED_MVN_BIAS",fixture("structured_mvn_bias",structured),fixed,"ProspectivePlanValidated")
stopifnot(v$contract$identity$declared_units==4L,v$contract$identity$declared_streams==4L,
    length(f("sl_5a_check")(v$contract$identity$allocation))==4L,
    v$contract$identity$resources$declared_work$primitives==64)
validate("CONTROL_STRUCTURED_MVN_TIGHT_PRIMITIVES",fixture("structured_mvn_tight",structured),
    policy(1,4,16,32,64,8,4),"ProspectivePlanValidated")
validate("CONTROL_TARGET_LITERAL_ONES",fixture("literal_ones",replace(structured,
    "rotated_center : ℝ(2) = zero(2)","rotated_center : ℝ(2) = vector([1, 1])")),fixed,
    "ProspectivePlanValidated")
validate("CONTROL_TARGET_DYNAMIC_ONES_FORM",fixture("target_ones_expression",replace(structured,
    "rotated_center : ℝ(2) = zero(2)","rotated_center : ℝ(2) = 1 + zero(2)")),fixed,"ProspectivePlanValidated")
shared <- replace(structured,"    method Rotate =",
    "    operation SampleSummary { output average : ℝ(2) = vector([mean(Y[:, 1]), mean(Y[:, 2])]) }\n    method Rotate =")
validate("CONTROL_SHARED_VECTOR",fixture("shared_vector",shared),modifyList(fixed,list(max_shared=4)),"ProspectivePlanValidated")
validate("CONTROL_STRUCTURED_MSE",fixture("structured_mse",replace(structured,"= bias(Rotate", "= mse(Rotate")),
    fixed,"ProspectivePlanValidated")
validate("CONTROL_STRUCTURED_RMSE",fixture("structured_rmse",replace(structured,"= bias(Rotate", "= rmse(Rotate")),
    fixed,"ProspectivePlanValidated")
requests <- replace(structured,"        RotatedBias = bias(Rotate.rotated, uncertainty = none)",
    "        RotatedBias = bias(Rotate.rotated)\n        RotatedMCSE = mcse(RotatedBias)")
requests <- replace(requests,"table(RotatedBias)","table(RotatedBias, RotatedMCSE)")
w <- validate("CONTROL_STRUCTURED_MCSE_PENDING",fixture("structured_mcse_pending",requests),fixed,"ProspectivePlanValidated")
two <- replace(requests,"    evaluate {",
    "    method Other = RotatedMoments(extent = context.n, sample = observed.Y, center = targets.rotated_center)\n    evaluate {")
two <- replace(two,"        RotatedMCSE = mcse(RotatedBias)",
    "        OtherBias = bias(Other.rotated)\n        Pair = paired_difference(RotatedBias, OtherBias)")
two <- replace(two,"table(RotatedBias, RotatedMCSE)","table(RotatedBias, OtherBias, Pair)")
validate("CONTROL_STRUCTURED_PAIRED_BIAS",fixture("structured_paired",two),fixed_two,"ProspectivePlanValidated")
validate("NEGATIVE_INCOMPATIBLE_DIMENSION",fixture("bad_dimension",replace(structured,
    "input sample : ℝ(extent, 2)","input sample : ℝ(extent, 3)")),fixed,
    "TEMPLATE_INPUT_SHAPE")

scalar <- s(file.path(root,"qualification/rc1/shared.siml"))
private <- replace(scalar,"    input statistic : ℝ\n    target center : ℝ",
    "    input statistic : ℝ\n    input forbidden : ℝ\n    target center : ℝ")
private <- replace(private,"Average(statistic = Common.average, center", "Average(statistic = Common.average, forbidden = context.mu, center")
validate("NEGATIVE_PRIVATE_INFORMATION",fixture("private_input",private),fixed_scalar,"TEMPLATE_SOURCE_PRIVATE")
pair <- replace(scalar,"        ShrinkBias = bias(Shrink.point, uncertainty = none)",
    "        ShrinkBias = bias(Shrink.point, uncertainty = none)\n        Pair = paired_difference(CommonBias, ShrinkBias)")
pair <- replace(pair,"table(CommonBias, ShrinkBias)","table(CommonBias, ShrinkBias, Pair)")
validate("CONTROL_SCALAR_COMPATIBLE_PAIR",fixture("scalar_compatible_pair",pair),fixed_scalar,"ProspectivePlanValidated")
wrong <- replace(pair,"        center : ℝ = mu","        center : ℝ = mu\n        other_center : ℝ = mu")
wrong <- replace(wrong,"ShrinkAverage(statistic = Common.average, center = targets.center)",
    "ShrinkAverage(statistic = Common.average, center = targets.other_center)")
validate("NEGATIVE_WRONG_EQUAL_REFERENCE_PAIR",fixture("wrong_equal_reference_pair",wrong),fixed_scalar,"RC3_PAIR_ALIGNMENT")

evaluate <- function(id,expression,expect,checker=function(x)TRUE) {
    x <- f("sl_e4_core")(expression,profile,list(),list(),"a2-static-pure",rc2=TRUE)
    diagnostic <- if(x$status=="Diagnostic")x$outcome$code else if(x$status!="Available")x$outcome$reasons[[1L]]$code else NULL
    stopifnot(!x$dispatch_authorized,identical(x$scientific_admission,"not_established"))
    result <- if(is.null(diagnostic))x$status else diagnostic
    enter(id,"pure supplied-operand kernel",result,expect,expression,data=x)
    if(identical(x$status,"Available"))stopifnot(checker(x))
    invisible(x)
}
evaluate("CONTROL_IDENTITY_LOOKUP","identity(2)","Available")
evaluate("CONTROL_ONES_ARRAY","1 + zero(3)","Available",function(x)all(f("sl_c4_values")(x$outcome)==1))
y <- "(transpose(matrix([[1, 2], [3, 4], [5, 6]])) @ (1 + zero(3))) / 3"
evaluate("CONTROL_ORDERED_VECTOR_MEAN",y,"Available",function(x)identical(f("sl_c4_values")(x$outcome),c(3,4)))
evaluate("CONTROL_COORDINATE_SHRINKAGE",
    "vector([2, 3, 4]) - (0.2 * vector([2, 3, 4])[1]) * matrix([[1,0,0],[0,1,0],[0,0,1]])[:,1]",
    "Available",function(x)max(abs(f("sl_c4_values")(x$outcome)-c(1.6,3,4)))<1e-14)
evaluate("CONTROL_MATRIX_MEAN_IS_SCALAR","mean(matrix([[1, 2], [3, 4]]))","Available",
    function(x)identical(f("sl_c4_values")(x$outcome),2.5))
evaluate("NEGATIVE_MATRIX_VECTOR_DIMENSION","matrix([[1, 0], [0, 1]]) @ vector([1, 2, 3])",
    "SHAPE")
evaluate("NEGATIVE_INDEFINITE_MVN","MVNormal(vector([1, 1]), matrix([[1, 1.25], [1.25, 1]]))",
    "COVARIANCE_NOT_PSD")
evaluate("NEGATIVE_INCOMPATIBLE_MVN","MVNormal(vector([1,1,1]), matrix([[1,0],[0,1]]))",
    "SHAPE")
for (p in c(2L,3L)) for (rho in c(0,0.5,0.6)) {
    A <- matrix(rho,p,p)
    diag(A) <- 1
    lit <- paste0("matrix([",paste(apply(A,1L,function(z)paste0("[",paste(z,collapse=", "),"]")),collapse=", "),"])")
    v <- paste0("vector([",paste(rep(1,p),collapse=", "),"])")
    id <- paste0("CONTROL_MVN_P",p,"_RHO",gsub("\\.","",as.character(rho)))
    expr <- paste0("MVNormal(",v,", ",lit,")")
    expect <- "Available"
    law <- evaluate(id,expr,expect,function(z) {
        d <- z$outcome$payload$rc2
        d$factor$rank==p&&d$steps==2L*p
    })
    evaluate(paste0(id,"_COV"),paste0("covariance(",expr,")"),expect,
        function(z)all(f("sl_c4_values")(z$outcome)==as.double(t(A))))
}
check(identical(f("sl_m1_source_hash")(r(src)),
    "23804451a8667649fb10ccece501db1eac8ab760803b692342d430bfa7f928ca"))
check(!inherits(compile,"error"))
check(nrow(table_design)==8L)
check(nrow(do.call(rbind,rows))==37L)
plan <- prospective$contract
check(!is.null(plan)&&!plan$dispatch_authorized&&!plan$scientific_admission)
h <- plan$identity
check(h$declared_units==32L&&h$declared_streams==32L&&length(h$evaluations)==24L)
check(identical(h$source_sha256,f("sl_m1_source_hash")(r(src))))
actual <- h$resources$declared_work
check(actual$primitives==5600&&actual$observations==1120&&actual$elements==2800)
check(actual$methods==96&&actual$shared==32&&actual$fits==0)
keys <- lapply(0:31,function(i)f("sl_rc2_task_local")(plan,i)$streams$X$record$request$address)
check(length(unique(vapply(keys,f("sl_w1e4_hash"),character(1))))==32L)
tight <- auth
tight$max_primitives <- 5599
check(disposition(probe(r(src),tight))=="RC2_RESOURCE_WORK")
unauthorized <- replace(s(src),"transpose(X) @ (1 + zero(n))","transpose(X) @ (rho + zero(n))")
check(disposition(probe(charToRaw(enc2utf8(unauthorized)),auth))=="RC1_SHARED_ACCESS")

seed1 <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
stopifnot(identical(seed0,seed1),identical(kind0,RNGkind()))
result <- do.call(rbind,rows)
write.table(result,file.path(out,"STATIC_RESULTS.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
saveRDS(receipt,file.path(out,"STATIC_RECEIPTS.rds"))
stopifnot(all(result$passed))
baseline <- read.delim(file.path(fixtures,"BASELINE_STATIC_RESULTS.tsv"),sep="\t")
check(identical(result$id,baseline$id)&&all(result$passed))
changes <- data.frame(id=result$id,baseline=baseline$observed,candidate=result$observed,changed=result$observed!=baseline$observed)
save_table(changes,"STATIC_EXPECTATION_TRANSITIONS.tsv")
cat("STATIC CONTROL CHECKS PASS",nrow(result),"checks; zero stochastic dispatch.\n")

ctx <- f("sl_rc2_graph_plan_local")(r(src),"a2-multivariate","r1",resources=auth)
check(identical(ctx$plan,plan))
model_rows <- list()
registered <- ctx$verified$scenarios
for(sid in h$scenario_order){
    b <- h$blocks[[sid]]
    q <- as.integer(table_design[sid,"p"])
    n <- as.integer(table_design[sid,"n"])
    rho <- table_design[sid,"rho"]
    check(identical(f("sl_c4_shape")(b$streams$X$type),c(n,q)))
    check(b$streams$X$primitive_bound==2L*n*q)
    S <- matrix(rho,q,q)
    diag(S) <- 1
    A <- list(SampleMean=diag(q),Uniform=0.8*diag(q),Coordinate=diag(c(.8,rep(1,q-1L))))
    obtained <- list()
    for(m in registered[[sid]]$methods){
        binding <- m$inputs$statistic
        port <- registered[[sid]]$operations[[f("sl_key_token")(binding$actual$source$owner)]]$ports[[binding$actual$source$name]]
        check(identical(binding$expected,port$type)&&identical(binding$actual$type,port$type))
        check(identical(f("sl_c4_shape")(binding$expected),q)&&
            identical(f("sl_b_dim_names")(binding$formal$type),"dimension"))
        p <- m$ports$point$role
        model <- f("sl_rc3_affine_model_local")(ctx,sid,p$qualifiers$port)
        check(!is.null(model)&&identical(model$axes,as.character(seq_len(q))))
        name <- m$owner$id
        if(!name%in%names(A)){
            members <- names(A)[endsWith(m$owner$id,names(A))]
            check(length(members)==1L,m$owner$id)
            name <- members[[1L]]
        }
        near(model$slope/model$denominator,A[[name]],tol=0)
        near(model$offset,rep(0,q),tol=0)
        check(identical(model$target,p$identity)&&identical(model$port,p$qualifiers$port))
        check(model$basis$count==n&&model$basis$width==q&&identical(model$basis$producer,h$generator))
        check(identical(model$basis$sampler,b$streams$X$request_template$contract))
        replay <- f("sl_rc1_reference_outcome_local")(ctx$verified,ctx$profile,p$identity)
        near(f("sl_c4_values")(replay),rep(1,q),tol=0)
        check(identical(replay$type,p$carrier))
        observed_sigma <- vapply(model$basis$parameters$covariance,f("sl_a4_unhex"),numeric(1))
        near(observed_sigma,as.double(t(S)))
        obtained[[name]] <- model
        model_rows[[length(model_rows)+1L]] <- data.frame(scenario=sid,n=n,p=q,rho=rho,
            method=name,basis_sha256=f("sl_w1e4_hash")(model$basis),
            projection_sha256=f("sl_w1e4_hash")(model$slope))
    }
    check(setequal(names(obtained),names(A)))
    for(i in names(A))for(j in names(A)){
        ai <- obtained[[i]]$slope/1e6
        aj <- obtained[[j]]$slope/1e6
        near(ai %*% matrix(vapply(obtained[[i]]$basis$parameters$covariance,f("sl_a4_unhex"),numeric(1)),q,byrow=TRUE) %*%
            t(aj)/n,A[[i]] %*% S %*% t(A[[j]])/n)
    }
}
models <- do.call(rbind,model_rows)
check(nrow(models)==24L)
save_table(models,"PROSPECTIVE_AFFINE_WITNESSES.tsv")

# Negative derivative and non-affine expression checks preserve the
# distinction between bounded witnesses and arbitrary array algorithms.
expr <- function(x)sl_parse_source(charToRaw(x),mode="expression")$tree
degree <- f("sl_rc3_vector_affine_degree_local")
check(degree(expr("a * a"),list(a=1))==2)
check(is.infinite(degree(expr("sqrt(a)"),list(a=1))))
check(is.infinite(degree(expr("a / a"),list(a=1))))
check(degree(expr("m @ a + b"),list(m=0,a=1,b=0))==1)
done("Q3 Q5 prospective")
