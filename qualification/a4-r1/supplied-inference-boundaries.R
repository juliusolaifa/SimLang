# The supplied bands and cohort entries are arithmetic controls. They carry
# no native execution claim and are never introduced into an event store.
supplied_inference_boundaries <- function(l,lr,full,restricted,x,y) {
    seal <- function(z) { z$sha256<-hash(z$record); z }
    wrong <- restricted
    wrong$record$fit$inference$rank<-2L
    check(lr(full,seal(wrong),x,y,"rank")$outcome$reasons[[1L]]$code=="unsupported_likelihood_nesting")
    wrong <- restricted
    wrong$record$fit$inference$model$link<-"identity"
    check(lr(full,seal(wrong),x,y,"link")$outcome$reasons[[1L]]$code=="unsupported_likelihood_nesting")
    wrong <- restricted
    wrong$record$fit$inference$likelihood$convention<-"weighted"
    check(lr(full,seal(wrong),x,y,"convention")$outcome$reasons[[1L]]$code=="unsupported_likelihood_nesting")
    wrong <- restricted
    wrong$record$unit$replicate<-2L
    check(lr(full,seal(wrong),x,y,"unit")$outcome$reasons[[1L]]$code=="incompatible_likelihood_operands")

    h <- l$context$plan$identity
    sid <- Filter(function(k)identical(h$blocks[[k]]$streams$y$row_family,"Poisson"),h$scenario_order)[[1L]]
    ports <- l$context$verified$scenarios[[sid]]$methods[[1L]]$ports
    available <- f("sl_inf_available_local")
    real <- f("sl_c_type")("NonnegativeReal")
    probability <- f("sl_c_type")("Probability")
    decision <- function(port,stat,p) {
        d <- port$inference
        result <- list(record=list(status="Available",result=available(probability,p,"supplied-p")))
        result$sha256 <- hash(result$record)
        f("sl_inf_realize_port_local")(port,list(store=setNames(list(stat),d$statistic)),
            setNames(list(result),d$probability),l$context,"supplied-decision",NULL)
    }
    wald <- ports$wald_decision
    wald$inference$alpha <- f("sl_d_level")("0.5")
    stat <- available(real,1,"supplied-z")
    reject <- function(z)z$outcome$payload$items[[1L]]$value
    check(identical(reject(decision(wald,stat,.5)),FALSE))
    check(identical(reject(decision(wald,stat,.5-2^-54)),TRUE))
    check(identical(reject(decision(wald,stat,.5+2^-53)),FALSE))
    cutoff <- qchisq(.95,1)
    band <- as.list(vapply(c(cutoff-1e-6,cutoff+1e-6),f("sl_a4_hex"),character(1)))
    stat <- available(real,cutoff,"supplied-lr-band",list(ordering_bits=band,basis="supplied_interval"))
    unreliable <- decision(ports$lr_decision,stat,2*pnorm(-sqrt(cutoff)))
    check(unreliable$status=="Unavailable"&&
        unreliable$outcome$reasons[[1L]]$code=="decision_boundary_unresolved")

    key <- function(n)f("sl_key")("evaluation",n,"r1")
    cell <- function(values,model=list(basis="supplied")) {
        list(status="Available",operation="coverage",denominator=length(values),target="supplied",
            contributions=lapply(seq_along(values),function(i)
                list(unit=list(slot=i),value=values[[i]],observation_sha256=paste0("obs",i))),
            model=model)
    }
    a <- cell(c(1,1,0,1))
    b <- cell(c(0,1,1,0))
    keys <- vapply(list(key("aa"),key("bb")),f("sl_key_token"),character(1))
    cells <- setNames(list(a,b),keys)
    paired <- list(form="comparison",key=key("ab"),operands=list(key("aa"),key("bb")))
    eval <- f("sl_inf_dependent_local")
    diff <- eval(paired,cells)
    near(diff$value,mean(c(1,0,-1,1)),0)
    mcse <- list(form="mcse",key=key("uncertainty"),operand=key("ab"))
    calc <- function(point) eval(mcse,setNames(list(point),f("sl_key_token")(key("ab"))))
    u <- calc(diff)
    near(u$value,sd(c(1,0,-1,1))/2,1e-15)
    check(identical(u$denominator,4L)&&!u$population_zero_variance_established)
    z <- eval(paired,setNames(list(a,a),keys))
    check(calc(z)$value==0&&calc(z)$observed_zero_variation&&!calc(z)$population_zero_variance_established)
    a$model <- NULL
    check(calc(a)$status=="Withheld"&&is.null(calc(a)$value))
    check(calc(cell(1))$status=="InsufficientReplications")
    b$contributions[[2L]]$observation_sha256<-"numerically-equal-wrong-observation"
    refuse(eval(paired,setNames(list(a,b),keys)),"INFERENCE_PAIR_CUSTODY")
}
