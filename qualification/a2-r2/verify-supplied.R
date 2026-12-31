source(file.path(commandArgs(TRUE)[[1L]],"qualification/a2-r1/helpers.R"))
for(n in c("sl_rc2_unit_local","sl_rc2_generator_local","sl_rc2_sample_local","sl_5b_open",
    "sl_5b_step","sl_rc2_fit_from_state_local","sl_m1_admit_method_local"))
    suppressMessages(trace(n,where=ns,print=FALSE,tracer=quote(stop("supplied-operand gate forbids scientific dispatch or admission"))))
stopifnot(as.character(packageVersion("SimLang"))=="0.0.0.9209")
a <- f("sl_b_scalar")("002.000e0")
normalized <- f("sl_i3_canonical")(a$exact)
orders <- rbind(c(1,2,3),c(1,3,2),c(2,1,3),c(2,3,1),c(3,1,2),c(3,2,1))
n_ast <- list(tag="name",name="n")
literal <- list(tag="number",value="2")
dim <- function(ast,bindings=list(),positive=FALSE)f("sl_b_dimension")(ast,bindings,positive)
bind <- function(v,authorized=TRUE,domain="PositiveInteger")f("sl_b_dim_binding")(domain,v,authorized)
real <- f("sl_c_type")("Real")
point <- f("sl_c_type")("PositiveInteger")
for(i in seq_len(nrow(orders))){
    v <- a[c(3,1,2)]
    v$exact <- a$exact[orders[i,]]
    check(identical(f("sl_b_checked_decimal")(v),normalized))
    v$exact <- f("sl_b_checked_decimal")(v)
    check(identical(f("sl_b_checked_decimal")(v),v$exact))
    check(f("sl_b_membership")(real,v)$status=="satisfied")
    check(identical(dim(n_ast,list(n=bind(v)),TRUE)$value,2L))
}
check(identical(dim(literal,positive=TRUE)$value,2L))
check(identical(dim(n_ast,list(n=bind(NULL)),TRUE)$status,"unresolved"))
refuse(dim(n_ast,list(n=bind(f("sl_i3_canonical")(a),FALSE))),"UNAUTHORIZED_DIMENSION")
refuse(dim(n_ast,list(n=bind(f("sl_b_scalar")("1.5")))),"DIMENSION_DOMAIN")
refuse(dim(list(tag="number",value="0"),positive=TRUE),"DIMENSION_DOMAIN")
bad <- a
bad$exact$digits <- "3"
refuse(dim(n_ast,list(n=bind(bad))),"REPRESENTATION")
bad <- a
bad$exact <- bad$exact[c(1L,2L,2L)]
refuse(dim(n_ast,list(n=bind(bad))),"DUPLICATE_FIELD")
bad <- a
bad$exact <- bad$exact[-2L]
refuse(dim(n_ast,list(n=bind(bad))),"REPRESENTATION")
bad <- a
bad$exact <- structure(bad$exact,class="invalid-decimal-cache")
refuse(dim(n_ast,list(n=bind(bad))),"PORTABLE")
bad <- a
bad$exact <- NULL
refuse(dim(n_ast,list(n=bind(bad))),"SCHEMA")
check(identical(dim(list(tag="number",value="2e1000001"))$status,"unresolved"))

# Valid scalar cache permutations must keep mathematical set and matrix equality.
canon <- f("sl_i3_canonical")(a)
seq_type <- f("sl_b_type")(sl_parse_source(charToRaw("Set(Real)"),mode="expression")$tree)
check(f("sl_b_membership")(seq_type,f("sl_b_set")(list(a,canon)))$status=="violated")
other <- f("sl_b_scalar")("3")
check(f("sl_b_membership")(seq_type,f("sl_b_set")(list(canon,other)))$status=="satisfied")
sym <- f("sl_b_type")(sl_parse_source(charToRaw("Symmetric(2)"),mode="expression")$tree)
m_rep <- f("sl_b_array")(c(2L,2L),list(other,a,canon,other))
check(f("sl_b_membership")(sym,m_rep)$status=="satisfied")
m_rep$items[[3L]] <- other
check(f("sl_b_membership")(sym,m_rep)$status=="violated")
check(f("sl_b_membership")(f("sl_c_type")("Real",list(f("sl_c_dim")(2L))),
    f("sl_b_array")(2L,list(a,canon)))$status=="satisfied")

math <- function(expr,expected,env=list(),store=list(),dimensions=list()){
    r <- eval_native(expr,env,store,dimensions)
    check(identical(r$status,"Available"),expr,diagnostic(r))
    shape <- if(!is.null(base::dim(expected)))base::dim(expected)else as.integer(length(expected))
    check(identical(f("sl_c4_shape")(r$outcome$type),shape),expr)
    near(value(r),if(is.matrix(expected))as.double(t(expected))else as.double(expected))
    r
}
fixture <- sl_read(file.path(fixtures,"StructuredDeterministicCustody.siml"))
text <- rawToChar(fixture)
stopifnot(lengths(regmatches(text,gregexpr("[2, 3]",text,fixed=TRUE)))==1L)
# This unexecuted fixture extends only the diagnostic carrier inventory.
supplied <- charToRaw(enc2utf8(sub("[2, 3]","[2, 3, 4]",text,fixed=TRUE)))
p <- policy(3,12,24,72,0,8,36,12)
context <- f("sl_rc2_lifecycle_local")(supplied,"a2r2-supplied","r1",resources=p)$context
h <- context$plan$identity
check(!context$plan$dispatch_authorized&&length(h$scenario_order)==3L)
report <- list()
for(q in 2:4){
    v <- f("sl_i3_canonical")(f("sl_b_scalar")(as.character(q)))
    scope <- list(p=f("sl_c_binding")(point,authorized=TRUE))
    operand <- list(p=f("sl_e4_input")(f("sl_a4_realize")(point,list(as.character(q)),"literal","p"),point))
    extent <- list(p=bind(v))
    math(sprintf("zero(%d)",q),numeric(q))
    math("zero(p)",numeric(q),scope,operand,extent)
    math(sprintf("identity(%d)",q),diag(q))
    math("identity(p)",diag(q),scope,operand,extent)
    math(sprintf("vector([%s])",paste(seq_len(q),collapse=",")),as.double(seq_len(q)))
    data <- rbind(seq_len(q),seq_len(q)+q)
    M <- sprintf("matrix([[ %s ],[ %s ]])",paste(data[1,],collapse=","),paste(data[2,],collapse=","))
    math(M,data)
    math(paste0("transpose(",M,") @ (1 + zero(2)) / 2"),colMeans(data))
    math("identity(p) @ (2 + zero(p))",rep(2,q),scope,operand,extent)

    bad <- scope
    bad$p$authorized <- FALSE
    check(eval_native("zero(p)",bad,operand,extent)$status!="Available")
    check(identical(diagnostic(eval_native("identity(p)",scope,operand,list(p=bind(v,FALSE)))),
        "UNAUTHORIZED_DIMENSION"))
    check(eval_native("identity(p)",scope,operand)$status!="Available")
    check(eval_native("identity(p) @ zero(1)",scope,operand,extent)$status!="Available")
    tampered <- v
    tampered$exact$digits <- "8"
    check(identical(diagnostic(eval_native("zero(p)",scope,operand,list(p=bind(tampered)))),
        "REPRESENTATION"))

    # Supply a represented array, not a generated observation or recorded unit.
    # The ephemeral projection exercises the real ABI, with no receipt admission.
    which_block <- which(vapply(h$blocks,function(b)
        f("sl_c4_shape")(b$streams$X$type)[[2L]]==q,logical(1)))
    check(length(which_block)==1L)
    task <- f("sl_rc2_task_local")(context$plan,h$blocks[[which_block]]$first_slot)
    ty <- task$streams$X$type
    x <- f("sl_a4_realize")(ty,as.list(as.double(t(data))),"native","supplied-operand",c(2L,q))
    check(identical(x$status,"Available"))
    row <- list(producer=h$generator,unit=task$unit,source="synthetic mathematical operand",
        observed=list(X=f("sl_e4_input")(x,ty)))
    observation <- list(record=row,sha256=f("sl_w1e4_hash")(row))
    check(identical(f("sl_c4_shape")(ty),c(2L,q)))
    refuse(f("sl_rc2_observed_operand_local")(context,observation,h$generator,"X",
        f("sl_c_type")("Real",list(f("sl_c_dim")(2L),f("sl_c_dim")(q+1L)))),"RC2_OBSERVATION_CUSTODY")

    shared <- f("sl_rc1_shared_realize_local")(context,task,NULL,observation$sha256,observation)
    port <- shared[[1L]]$record$ports$average
    check(length(shared)==1L&&identical(port$result$status,"Available"),
        q,diagnostic(port$result))
    check(identical(shared[[1L]]$record$observation_sha256,observation$sha256))
    avg <- colMeans(data)
    near(value(port$result),avg)
    expected <- list(SampleMean=avg,Uniform=.8*avg,Coordinate=c(.8*avg[1L],avg[-1L]))
    for(key in h$methods){
        method <- names(expected)[endsWith(key$id,names(expected))]
        check(length(method)==1L,key$id)
        m <- context$verified$scenarios[[task$unit$scenario]]$methods[[f("sl_key_token")(key)]]
        session <- f("sl_rc2_method_session_local")(context,task,key,m,observation,shared)
        check(identical(session$links$statistic$port,port$port)&&
            identical(session$links$statistic$producer_sha256,shared[[1L]]$sha256)&&
            identical(session$links$statistic$result_sha256,port$result_sha256))
        check(identical(session$state$store$statistic$outcome$type,m$inputs$statistic$expected))
        refusal <- session
        refusal$state$env$statistic$authorized <- FALSE
        blocked <- f("sl_m1_realize_method_local")(context,task,key,NULL,observation$sha256,TRUE,
            session=refusal)
        check(blocked$outputs$point$record$status!="Available")
        r <- f("sl_m1_realize_method_local")(context,task,key,NULL,observation$sha256,TRUE,session=session)
        estimate <- r$outputs$point$record$result
        check(identical(estimate$status,"Available"),q,method,diagnostic(estimate))
        check(identical(f("sl_c4_shape")(estimate$outcome$type),q))
        near(value(estimate),expected[[method]])
        report[[length(report)+1L]] <- data.frame(width=q,method=method,coordinate=seq_len(q),
            shared=value(port$result),expected_shared=avg,actual=value(estimate),expected=expected[[method]],
            scope="supplied_operand_math_only")
    }
}
save_table(do.call(rbind,report),"r2-supplied-mathematical-results.tsv")
done("R2C supplied operands, widths 2, 3 and 4")
