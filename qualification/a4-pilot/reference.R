# Reuse the independent A3 row-law and balanced-design reference arithmetic.
# Independent base R arithmetic over retained inputs. No SimLang evaluation or RNG.
unhex <- function(x){
    check(is.character(x)&&length(x)==1L&&grepl("^[0-9a-f]{16}$",x))
    i <- seq.int(1L,15L,by=2L)
    readBin(as.raw(strtoi(substring(x,i,i+1L),16L)),"double",n=1L,size=8L,endian="big")
}
decode <- function(x)unname(vapply(x,unhex,numeric(1)))
represented <- function(x){
    check(identical(x[["status"]],"Available"))
    unname(vapply(x[["payload"]][["items"]],function(i){
        check(identical(i[["kind"]],"binary64"))
        unhex(i[["bits"]])
    },numeric(1L)))
}
tx <- function(r)represented(r[["outcome"]])
scenario <- function(b) {
    read <- function(name)represented(b[["premises"]][[name]][["outcome"]])
    n <- as.integer(read("n"))
    model <- read("model")
    check(n%in%c(20L,40L)&&model%in%1:2&&read("beta0")==0.5&&read("beta1")%in%c(0,0.5))
    x <- rep(c(-1,1),each=n/2L)
    beta <- c(read("beta0"),read("beta1"))
    list(n=n,family=c("Normal","Poisson")[[model]],x=x,beta=beta,eta=beta[[1L]]+beta[[2L]]*x)
}
equal_word <- function(x,y)stopifnot(identical(as.double(x),as.double(y)))
m1 <- 4294967087
m2 <- 4294944443
mul_mod <- function(a,b,m) {
    total <- 0
    while(b>0) {
        if(b%%2==1) total <- (total+a)%%m
        a <- 2*a%%m
        b <- floor(b/2)
    }
    total
}
mat_vec <- function(A,x,m) vapply(seq_len(nrow(A)),function(i)
    sum(vapply(seq_along(x),function(j)mul_mod(A[i,j],x[j],m),numeric(1)))%%m,numeric(1))
square_mod <- function(A,m) sapply(seq_len(ncol(A)),function(k)mat_vec(A,A[,k],m))
jump_matrix <- function(A,m) {
    for(i in seq_len(127L))A <- square_mod(A,m)
    A
}
stream_initial <- function(seed,count) {
    w <- numeric(6L)
    advance <- function(x)(69069*x+1)%%4294967296
    for(i in seq_len(50L))seed <- advance(seed)
    for(i in seq_along(w)) {
        seed <- advance(seed)
        while(seed>=m2)seed <- advance(seed)
        w[[i]] <- seed
    }
    A <- matrix(c(0,1,0,0,0,1,m1-810728,1403580,0),3L,byrow=TRUE)
    B <- matrix(c(0,1,0,0,0,1,m2-1370589,0,527612),3L,byrow=TRUE)
    JA <- jump_matrix(A,m1)
    JB <- jump_matrix(B,m2)
    starts <- vector("list",count)
    for(i in seq_len(count)) {
        starts[[i]] <- w
        w <- c(mat_vec(JA,w[1:3],m1),mat_vec(JB,w[4:6],m2))
    }
    starts
}
# Reproduce the allocation words by independent modular arithmetic. Verify
# the existing numerators and both cursor states, without sampling another unit.
check_observation <- function(obs,task,plan,starts,j){
    h <- plan[["identity"]]
    b <- h[["blocks"]][[task[["unit"]][["scenario"]]]]
    sc <- scenario(b)
    rec <- obs[["record"]]
    check(identical(rec[["status"]],"Available")&&identical(rec[["unit"]],task[["unit"]])&&
        identical(rec[["producer"]],h[["generator"]])&&identical(rec[["plan_id"]],plan[["plan_id"]]))
    check(identical(names(rec[["observed"]]),c("x","y"))&&
        identical(rec[["records"]][["x"]][["result"]],rec[["observed"]][["x"]])&&identical(rec[["records"]][["y"]][["result"]],rec[["observed"]][["y"]]))
    x <- tx(rec[["observed"]][["x"]])
    y <- tx(rec[["observed"]][["y"]])
    check(identical(x,sc[["x"]])&&length(y)==sc[["n"]])
    draw <- rec[["records"]][["y"]]
    law <- draw[["law"]][["outcome"]]
    d <- law[["payload"]][["rc2"]]
    sample <- draw[["sample"]]
    count <- if(sc[["family"]]=="Normal")2L else 1L
    K <- sc[["n"]]*count
    rr <- task[["streams"]][["y"]][["record"]]
    check(identical(law[["type"]][["law"]],"IndependentRows")&&identical(d[["family"]],sc[["family"]])&&
        length(d[["rows"]])==sc[["n"]]&&identical(sample[["row_steps"]],as.list(rep(count,sc[["n"]])))&&
        identical(d[["row_steps"]],sample[["row_steps"]])&&d[["steps"]]==K)
    check(identical(sample[["algorithm"]],"ordered-selected-rows-v1")&&sample[["count"]]==1L&&
        sample[["primitive_steps"]]==K&&length(sample[["numerators"]])==K&&
        sample[["start"]][["used"]]==0L&&sample[["cursor"]][["used"]]==K)
    for(cursor in list(sample[["start"]],sample[["cursor"]]))
        check(identical(cursor[["backend"]],"R-explicit-MRG32k3a-R-init-r1")&&
            identical(cursor[["config"]],h[["config"]])&&identical(cursor[["record"]],rr))
    check(rr[["slot"]]==j&&identical(rr[["request"]][["address"]][["scenario"]],task[["unit"]][["scenario"]])&&
        identical(rr[["request"]][["address"]][["replicate"]],task[["unit"]][["replicate"]])&&rr[["request"]][["budget"]]==K&&
        identical(rr[["request"]][["address"]][["role"]],"data"))
    current <- starts[[j+1L]]
    equal_word(sample[["start"]][["state"]],current)
    for(k in seq_len(K)){
        a <- (mul_mod(current[[2L]],1403580,m1)-mul_mod(current[[1L]],810728,m1))%%m1
        bword <- (mul_mod(current[[6L]],527612,m2)-mul_mod(current[[4L]],1370589,m2))%%m2
        equal_word(if(a>bword)a-bword else a-bword+m1,sample[["numerators"]][[k]])
        current <- c(current[2:3],a,current[5:6],bword)
    }
    equal_word(current,sample[["cursor"]][["state"]])
    u <- sample[["numerators"]]/(m1+1)
    row_alg <- vapply(d[["rows"]],function(r)r[["profile"]][["algorithm"]],character(1))
    if(sc[["family"]]=="Normal"){
        mu <- vapply(d[["rows"]],function(r)decode(r[["parameters"]][["mean"]]),numeric(1))
        variance <- vapply(d[["rows"]],function(r)decode(r[["parameters"]][["variance"]]),numeric(1))
        odd <- seq.int(1L,K,by=2L)
        expected <- sc[["eta"]]+sqrt(-2*log(u[odd]))*cos(2*pi*u[odd+1L])
        check(identical(mu,sc[["eta"]])&&all(variance==1)&&all(row_alg=="normal-box-muller-represented-v1"))
        near(y,expected,3e-14,"Normal retained observations")
        param <- mu
    }else{
        rate <- vapply(d[["rows"]],function(r)decode(r[["parameters"]][["rate"]]),numeric(1))
        near(rate,exp(sc[["eta"]]),2e-15,"Poisson represented row rates")
        check(all(row_alg=="poisson-inverse-cdf-v1"))
        # Independent inversion of the Poisson series, with a strict CDF bracket.
        one <- function(prob,lambda) {
            k <- 0L
            mass <- exp(-lambda)
            total <- mass
            while(prob>total){
                k <- k+1L
                stopifnot(k<=512L)
                mass <- mass*lambda/k
                total <- total+mass
            }
            as.double(k)
        }
        expected <- vapply(seq_len(sc[["n"]]),function(i)one(u[[i]],exp(sc[["eta"]][[i]])),numeric(1))
        check(identical(y,expected)&&all(stats::ppois(y-1,rate)<u)&&all(u<=stats::ppois(y,rate)))
        param <- rate
    }
    list(x=x,y=y,scenario=sc,rows=data.frame(slot=j,scenario=task[["unit"]][["scenario"]],replicate=task[["unit"]][["replicate"]],
        family=sc[["family"]],row=seq_len(sc[["n"]]),x=x,eta=sc[["eta"]],parameter=param,response=y,reference=expected,
        observation_sha256=obs[["sha256"]]))
}
exists_finite <- function(sc,y,full) {
    if(sc[["family"]]=="Normal")return(TRUE)
    if(full)all(vapply(c(-1,1),function(g)sum(y[sc[["x"]]==g])>0,logical(1)))else sum(y)>0
}
analytic <- function(sc,y,full) {
    if(!exists_finite(sc,y,full))return(NULL)
    if(sc[["family"]]=="Normal"){
        p <- c(mean(y),if(full)mean(sc[["x"]]*y)else 0)
        residual <- y-p[[1L]]-sc[["x"]]*p[[2L]]
        se <- sqrt(sum(residual^2)/(sc[["n"]]*(sc[["n"]]-if(full)2L else 1L)))
        return(list(point=p,se=rep(se,if(full)2L else 1L)))
    }
    if(!full)return(list(point=c(log(mean(y)),0),se=1/sqrt(sum(y))))
    totals <- c(sum(y[sc[["x"]]<0]),sum(y[sc[["x"]]>0]))
    logits <- log(totals/(sc[["n"]]/2))
    list(point=c(mean(logits),diff(logits)/2),se=rep(sqrt(sum(1/totals)/4),2L))
}

interval <- function(x) {
    p <- x[["record"]][["result"]][["outcome"]][["payload"]]
    decode(c(p[["lower_bits"]],p[["upper_bits"]]))
}
probability <- function(x) represented(x[["record"]][["result"]][["outcome"]])[[1L]]
decision <- function(x) x[["record"]][["result"]][["outcome"]][["payload"]][["items"]][[1L]][["value"]]

verify_unit <- function(unit,slot) {
    r <- unit[["record"]]
    task <- tasks[[slot+1L]]
    check(identical(r[["status"]],"Recorded")&&identical(r[["slot"]],slot)&&
        identical(r[["unit"]],task[["unit"]])&&identical(r[["plan_id"]],plan[["plan_id"]])&&
        identical(hash(r),unit[["sha256"]])&&length(r[["methods"]])==1L,"unit and method identity")
    obs <- r[["observation"]]
    observation <- check_observation(obs,task,plan,starts,slot)
    sc <- observation[["scenario"]]
    x <- observation[["x"]]
    y <- observation[["y"]]
    gaussian <- sc[["family"]]=="Normal"
    full_valid <- exists_finite(sc,y,TRUE)
    method <- r[["methods"]][[1L]]
    def <- life[["context"]][["verified"]][["scenarios"]][[r[["unit"]][["scenario"]]]][["methods"]][[1L]]
    outputs <- method[["outputs"]]
    admissions <- method[["admission"]]
    inactive <- if(gaussian)c("lr_probability","lr_decision")else
        c("student_probability","student_decision","student_interval")
    check(identical(names(admissions),names(outputs))&&length(outputs)==10L&&
        identical(names(method[["adapter_fits"]]),if(gaussian)"full"else c("full","restricted")))
    for(n in names(outputs)){
        a <- admissions[[n]]
        o <- outputs[[n]]
        check(identical(a[["role"]],def[["ports"]][[n]][["role"]])&&identical(a[["unit"]],r[["unit"]])&&
            identical(a[["output_sha256"]],o[["sha256"]])&&identical(o[["sha256"]],hash(o[["record"]])))
        if(n%in%inactive)check(identical(a[["status"]],"NotApplicable"))
    }
    refs <- list()
    fitted <- list()
    for(n in names(method[["adapter_fits"]])){
        fit <- method[["adapter_fits"]][[n]]
        rec <- fit[["record"]]
        q <- rec[["fit"]]
        registered <- def[["locals"]][[n]][["adapter"]]
        logged <- meter[["host_calls"]][[paste(slot,registered[["key"]],sep="/")]]
        full <- n=="full"
        ref <- analytic(sc,y,full)
        check(identical(fit[["sha256"]],hash(rec))&&identical(rec[["plan_id"]],plan[["plan_id"]])&&
            identical(rec[["unit"]],task[["unit"]])&&identical(rec[["entry_sha256"]],registered[["entry_sha256"]])&&
            identical(rec[["observation_sha256"]],obs[["sha256"]])&&
            identical(rec[["operands_sha256"]],hash(list(x,y))),"authenticated model and observed operands")
        if(is.null(ref)){
            check(identical(q[["status"]],"TerminalScientificFailure")&&
                identical(q[["reason"]],"poisson_finite_mle_nonexistent")&&
                identical(q[["host_attempted"]],FALSE)&&is.null(logged),"positive-count existence gate")
            next
        }
        check(identical(q[["status"]],"Available")&&isTRUE(q[["host_attempted"]])&&isTRUE(logged[["returned"]])&&
            identical(logged[["entry_sha256"]],rec[["entry_sha256"]])&&identical(logged[["operand_sha256"]],rec[["operands_sha256"]]))
        check(identical(names(q[["coefficient_bits"]]),c("intercept","slope"))&&
            identical(names(q[["se_bits"]]),if(full)c("intercept","slope")else"intercept"))
        coefficients <- decode(q[["coefficient_bits"]])
        se <- decode(q[["se_bits"]])
        near(coefficients,ref[["point"]],2e-8,"closed-form coefficients")
        near(se,ref[["se"]],2e-8,"closed-form statistical standard errors")
        rank <- if(full)2L else 1L
        design <- if(full)cbind(1,x)else matrix(1,sc[["n"]],1L)
        provenance <- q[["inference"]]
        check(provenance[["rank"]]==rank&&provenance[["residual_df"]]==sc[["n"]]-rank&&
            provenance[["rows"]]==sc[["n"]]&&identical(provenance[["design_sha256"]],hash(design))&&
            identical(provenance[["model"]][["key"]],registered[["key"]]))
        if(!full)check(identical(q[["coefficient_bits"]][["slope"]],"0000000000000000")&&
            identical(provenance[["model"]][["estimated"]],list("intercept"))&&
            !"slope"%in%names(q[["se_bits"]]),"structurally fixed slope")
        if(!gaussian){
            lambda <- exp(coefficients[[1L]]+x*coefficients[[2L]])
            likelihood <- provenance[["likelihood"]]
            check(identical(likelihood[["convention"]],"unweighted_independent_poisson_log_mass_r1")&&
                identical(likelihood[["rates_sha256"]],hash(lambda)),"likelihood and fitted rates")
            near(decode(likelihood[["bits"]]),sum(dpois(y,lambda,log=TRUE)),2e-13,"normalized log mass")
        }
        fitted[[n]] <- list(point=coefficients,se=se,sha256=fit[["sha256"]])
        refs[[n]] <- ref
    }
    ref_metrics <- list()
    procedures <- setdiff(c("wald","student","lr"),if(gaussian)"lr"else"student")
    if(full_valid){
        near(tx(outputs[["point"]][["record"]][["result"]]),refs[["full"]][["point"]],2e-8,"projected point")
        near(tx(outputs[["model_se"]][["record"]][["result"]]),refs[["full"]][["se"]],2e-8,"projected model SE")
        check(identical(admissions[["point"]][["fit_sha256"]],admissions[["model_se"]][["fit_sha256"]])&&
            identical(admissions[["point"]][["status"]],"Admitted")&&identical(admissions[["model_se"]][["status"]],"Admitted"))
        z <- fitted[["full"]][["point"]][[2L]]/fitted[["full"]][["se"]][[2L]]
        z_ref <- refs[["full"]][["point"]][[2L]]/refs[["full"]][["se"]][[2L]]
        for(k in procedures){
            p <- outputs[[paste0(k,"_probability")]]
            d <- outputs[[paste0(k,"_decision")]]
            fit_ids <- if(k=="lr")lapply(fitted,"[[","sha256")else list(full=fitted[["full"]][["sha256"]])
            for(suffix in c("_probability","_decision",if(k!="lr")"_interval"))
                check(identical(admissions[[paste0(k,suffix)]][["fit_sha256"]],fit_ids),"exact fitted-model reuse")
            if(k=="lr"){
                S <- c(sum(y[x<0]),sum(y[x>0]))
                statistic_ref <- 2*sum(S*log(2*S/sum(S)))
                proof <- p[["record"]][["result"]][["proof"]][["statistic"]]
                if(S[[1L]]==S[[2L]]&&identical(proof[["status"]],"Unavailable")&&
                    identical(proof[["outcome"]][["reasons"]][[1L]][["code"]],"likelihood_order_unresolved")){
                    ordering <- decode(proof[["proof"]][["ordering_bits"]])
                    check(length(ordering)==2L&&ordering[[1L]]<=0&&ordering[[2L]]>=0&&
                        admissions[["lr_probability"]][["status"]]=="Withheld"&&admissions[["lr_decision"]][["status"]]=="Withheld",
                        "registered likelihood equality withholding")
                    ref_metrics[[k]] <- list(status="Withheld")
                    next
                }
                statistic <- represented(proof[["outcome"]])[[1L]]
                near(statistic,statistic_ref,2e-10,"closed-form Poisson LRT statistic")
                if(statistic_ref==0)check(identical(proof[["proof"]][["basis"]],"structurally_equal_fitted_likelihood"))
                p_ref <- pchisq(statistic_ref,1,lower.tail=FALSE)
                p_exact_input <- pchisq(statistic,1,lower.tail=FALSE)
                critical <- NA_real_
            }else{
                proof <- p[["record"]][["result"]][["proof"]]
                near(represented(proof[["statistic"]][["outcome"]]),z,1e-12,"projected standardized coefficient")
                if(k=="student"){
                    df <- sc[["n"]]-2L
                    check(identical(proof[["residual_df"]],df))
                    p_ref <- 2*pt(-abs(z_ref),df)
                    p_exact_input <- 2*pt(-abs(z),df)
                    critical <- qt(.975,df)
                }else{
                    p_ref <- 2*pnorm(-abs(z_ref))
                    p_exact_input <- 2*pnorm(-abs(z))
                    critical <- qnorm(.975)
                }
            }
            near(probability(p),p_exact_input,2e-12,"tail at represented statistic")
            near(probability(p),p_ref,3e-8,"tail at independent mathematical statistic")
            check(admissions[[paste0(k,"_probability")]][["status"]]=="Admitted"&&
                admissions[[paste0(k,"_decision")]][["status"]]=="Admitted"&&
                identical(decision(d),p_exact_input<.05)&&identical(decision(d),p_ref<.05)&&
                identical(d[["record"]][["result"]][["proof"]][["probability_sha256"]],p[["sha256"]]),"strict hypothesis decision")
            ci <- NULL
            if(k!="lr"){
                ci <- refs[["full"]][["point"]][[2L]]+c(-1,1)*critical*refs[["full"]][["se"]][[2L]]
                i <- outputs[[paste0(k,"_interval")]]
                check(admissions[[paste0(k,"_interval")]][["status"]]=="Admitted")
                near(interval(i),fitted[["full"]][["point"]][[2L]]+c(-1,1)*critical*fitted[["full"]][["se"]][[2L]],2e-12,
                    "endpoints at represented fit")
                near(interval(i),ci,5e-8,"independent interval endpoints")
            }
            ref_metrics[[k]] <- list(status="Admitted",probability=p_ref,reject=as.double(p_ref<.05),
                interval=ci)
        }
    }else{
        check(admissions[["point"]][["status"]]=="TerminalScientificFailure"&&admissions[["model_se"]][["status"]]=="Withheld")
        for(k in procedures){
            names0 <- paste0(k,c("_probability","_decision",if(k!="lr")"_interval"))
            check(all(vapply(admissions[names0],function(a)a[["status"]]=="TerminalScientificFailure"&&
                a[["reason"]]=="poisson_finite_mle_nonexistent",logical(1))),"expected mathematical nonexistence")
            ref_metrics[[k]] <- list(status="TerminalScientificFailure")
        }
    }
    output_checks <- do.call(rbind,lapply(names(admissions),function(n){
        a <- admissions[[n]]
        data.frame(slot,port=n,status=a[["status"]],reason=if(is.null(a[["reason"]]))""else a[["reason"]],
            output_sha256=a[["output_sha256"]])
    }))
    list(unit=r[["unit"]],slot=slot,observation=observation[["rows"]],observation_sha256=obs[["sha256"]],
        unit_sha256=unit[["sha256"]],reference=ref_metrics,fit_refs=refs,fits=fitted,output_checks=output_checks)
}
