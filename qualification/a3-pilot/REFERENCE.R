# Independent base R arithmetic over retained inputs. No SimLang evaluation or RNG.
check <- function(ok, where=deparse(substitute(ok))) {
    if(!isTRUE(ok))stop(paste("A3 check failed:",paste(where,collapse=" ")),call.=FALSE)
}
near <- function(a,b,tolerance=2e-12,where=deparse(substitute(a))) {
    check(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&
        all(abs(as.double(a)-as.double(b))<=tolerance*pmax(1,abs(as.double(b)))),where)
}
unhex <- function(x){
    check(is.character(x)&&length(x)==1L&&grepl("^[0-9a-f]{16}$",x))
    i <- seq.int(1L,15L,by=2L)
    readBin(as.raw(strtoi(substring(x,i,i+1L),16L)),"double",n=1L,size=8L,endian="big")
}
decode <- function(x)unname(vapply(x,unhex,numeric(1)))
represented <- function(x){
    check(identical(x$status,"Available"))
    unname(vapply(x$payload$items,function(i){
        check(identical(i$kind,"binary64"))
        unhex(i$bits)
    },numeric(1L)))
}
tx <- function(r)represented(r$outcome)
method_name <- function(key) {
    if(endsWith(key$id,"4:Full"))return("Full")
    check(endsWith(key$id,"10:Restricted"))
    "Restricted"
}
scenario <- function(b) {
    read <- function(name)represented(b$premises[[name]]$outcome)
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
    h <- plan$identity
    b <- h$blocks[[task$unit$scenario]]
    sc <- scenario(b)
    rec <- obs$record
    check(identical(rec$status,"Available")&&identical(rec$unit,task$unit)&&
        identical(rec$producer,h$generator)&&identical(rec$plan_id,plan$plan_id))
    check(identical(names(rec$observed),c("x","y"))&&
        identical(rec$records$x$result,rec$observed$x)&&identical(rec$records$y$result,rec$observed$y))
    x <- tx(rec$observed$x)
    y <- tx(rec$observed$y)
    check(identical(x,sc$x)&&length(y)==sc$n)
    draw <- rec$records$y
    law <- draw$law$outcome
    d <- law$payload$rc2
    sample <- draw$sample
    count <- if(sc$family=="Normal")2L else 1L
    K <- sc$n*count
    rr <- task$streams$y$record
    check(identical(law$type$law,"IndependentRows")&&identical(d$family,sc$family)&&
        length(d$rows)==sc$n&&identical(sample$row_steps,as.list(rep(count,sc$n)))&&
        identical(d$row_steps,sample$row_steps)&&d$steps==K)
    check(identical(sample$algorithm,"ordered-selected-rows-v1")&&sample$count==1L&&
        sample$primitive_steps==K&&length(sample$numerators)==K&&
        sample$start$used==0L&&sample$cursor$used==K)
    for(cursor in list(sample$start,sample$cursor))
        check(identical(cursor$backend,"R-explicit-MRG32k3a-R-init-r1")&&
            identical(cursor$config,h$config)&&identical(cursor$record,rr))
    check(rr$slot==j&&identical(rr$request$address$scenario,task$unit$scenario)&&
        identical(rr$request$address$replicate,task$unit$replicate)&&rr$request$budget==K&&
        identical(rr$request$address$role,"data"))
    current <- starts[[j+1L]]
    equal_word(sample$start$state,current)
    for(k in seq_len(K)){
        a <- (mul_mod(current[[2L]],1403580,m1)-mul_mod(current[[1L]],810728,m1))%%m1
        bword <- (mul_mod(current[[6L]],527612,m2)-mul_mod(current[[4L]],1370589,m2))%%m2
        equal_word(if(a>bword)a-bword else a-bword+m1,sample$numerators[[k]])
        current <- c(current[2:3],a,current[5:6],bword)
    }
    equal_word(current,sample$cursor$state)
    u <- sample$numerators/(m1+1)
    row_alg <- vapply(d$rows,function(r)r$profile$algorithm,character(1))
    if(sc$family=="Normal"){
        mu <- vapply(d$rows,function(r)decode(r$parameters$mean),numeric(1))
        variance <- vapply(d$rows,function(r)decode(r$parameters$variance),numeric(1))
        odd <- seq.int(1L,K,by=2L)
        expected <- sc$eta+sqrt(-2*log(u[odd]))*cos(2*pi*u[odd+1L])
        check(identical(mu,sc$eta)&&all(variance==1)&&all(row_alg=="normal-box-muller-represented-v1"))
        near(y,expected,3e-14,"Normal retained observations")
        param <- mu
    }else{
        rate <- vapply(d$rows,function(r)decode(r$parameters$rate),numeric(1))
        near(rate,exp(sc$eta),2e-15,"Poisson represented row rates")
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
        expected <- vapply(seq_len(sc$n),function(i)one(u[[i]],exp(sc$eta[[i]])),numeric(1))
        check(identical(y,expected)&&all(stats::ppois(y-1,rate)<u)&&all(u<=stats::ppois(y,rate)))
        param <- rate
    }
    list(x=x,y=y,scenario=sc,rows=data.frame(slot=j,scenario=task$unit$scenario,replicate=task$unit$replicate,
        family=sc$family,row=seq_len(sc$n),x=x,eta=sc$eta,parameter=param,response=y,reference=expected,
        observation_sha256=obs$sha256))
}
exists_finite <- function(sc,y,full) {
    if(sc$family=="Normal")return(TRUE)
    if(full)all(vapply(c(-1,1),function(g)sum(y[sc$x==g])>0,logical(1)))else sum(y)>0
}
analytic <- function(sc,y,full) {
    if(!exists_finite(sc,y,full))return(NULL)
    if(sc$family=="Normal"){
        p <- c(mean(y),if(full)mean(sc$x*y)else 0)
        residual <- y-p[[1L]]-sc$x*p[[2L]]
        se <- sqrt(sum(residual^2)/(sc$n*(sc$n-if(full)2L else 1L)))
        return(list(point=p,se=rep(se,if(full)2L else 1L)))
    }
    if(!full)return(list(point=c(log(mean(y)),0),se=1/sqrt(sum(y))))
    totals <- c(sum(y[sc$x<0]),sum(y[sc$x>0]))
    logits <- log(totals/(sc$n/2))
    list(point=c(mean(logits),diff(logits)/2),se=rep(sqrt(sum(1/totals)/4),2L))
}
