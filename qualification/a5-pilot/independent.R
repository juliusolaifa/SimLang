# R reads already retained values. All fields are extracted by exact name.
hex_value <- function(x) {
    need(is.character(x) && length(x) == 1L && grepl("^[0-9a-f]{16}$", x), "binary64 encoding")
    i <- seq(1L, 15L, 2L)
    readBin(as.raw(strtoi(substring(x, i, i+1L), 16L)), "double", n=1L, size=8L, endian="big")
}
hex_bits <- function(x) paste(format(writeBin(as.double(x), raw(),size=8L,endian="big")),collapse="")
values_of <- function(x) vapply(x[["outcome"]][["payload"]][["items"]],
    function(v)hex_value(v[["bits"]]),numeric(1),USE.NAMES=FALSE)
numbers <- function(x) vapply(x,hex_value,numeric(1),USE.NAMES=FALSE)
must_equal <- function(a,b,label) need(identical(a,b),label)
near <- function(a,b,label,tol=3e-13) need(length(a)==length(b)&&all(is.finite(a))&&
    all(is.finite(b))&&all(abs(a-b)<=tol*pmax(1,abs(b))),label)
unique_fields <- function(x) {
    if(!is.list(x))return(TRUE)
    !anyDuplicated(names(x))&&all(vapply(x,unique_fields,logical(1)))
}
law_params <- function(x) lapply(x[["outcome"]][["payload"]][["rc2"]][["parameters"]],numbers)
read_premises <- function(block) lapply(block[["premises"]],function(x)
    numbers(lapply(x[["outcome"]][["payload"]][["items"]],function(i)i[["bits"]])))
sample_rows <- function(record,stream,component,slot,sample_expected) {
    sample <- record[["sample"]]
    start <- sample[["start"]]
    end <- sample[["cursor"]]
    must_equal(record[["status"]],"Available","generated result available")
    must_equal(sample[["algorithm"]],sample_expected,"registered sampler")
    must_equal(record[["result"]][["backend"]],sample_expected,"realized sampler backend")
    must_equal(sample[["law_sha256"]],hash(record[["law"]][["outcome"]]),"sampler law identity")
    must_equal(start[["record"]],stream[["record"]],"allocation start record")
    must_equal(end[["record"]],stream[["record"]],"allocation end record")
    must_equal(start[["config"]],plan[["identity"]][["allocation"]][["config"]],"allocation config")
    must_equal(end[["config"]],start[["config"]],"cursor config")
    need(start[["used"]]==0L&&end[["used"]]==sample[["primitive_steps"]]&&
        end[["used"]]==stream[["primitive_bound"]]&&sample[["count"]]==stream[["count"]],
        "stream use and reserved count")
    must_equal(sample[["evidence"]],"represented_law_fixed_grid","sampler evidence class")
    need(length(sample[["numerators"]])==end[["used"]]&&
        all(sample[["numerators"]]==trunc(sample[["numerators"]])), "numerator inventory")
    words <- function(x)paste(sprintf("%.0f",x),collapse=",")
    data.frame(scientific_slot=slot,stream_slot=start[["record"]][["slot"]],component=component,
        seed=start[["config"]][["seed"]],start=words(start[["state"]]),end=words(end[["state"]]),
        used=end[["used"]],numerators=words(sample[["numerators"]]))
}

audit_unit <- function(receipt,task) {
    h <- plan[["identity"]]
    r <- receipt[["record"]]
    unit <- task[["unit"]]
    slot <- task[["slot"]]
    sid <- unit[["scenario"]]
    block <- h[["blocks"]][[sid]]
    p <- read_premises(block)
    streams <- task[["streams"]]
    must_equal(r[["unit"]],unit,"exact scientific unit")
    must_equal(r[["slot"]],slot,"exact scientific slot")
    must_equal(r[["plan_id"]],plan[["plan_id"]],"effective plan")
    must_equal(receipt[["sha256"]],hash(r),"unit receipt digest")
    must_equal(r[["status"]],"Recorded","expected scientific unit status")
    obs <- r[["observation"]]
    o <- obs[["record"]]
    must_equal(obs[["sha256"]],hash(o),"observation receipt digest")
    must_equal(o[["plan_id"]],r[["plan_id"]],"observation plan custody")
    must_equal(o[["unit"]],unit,"observation unit custody")
    must_equal(o[["producer"]],h[["generator"]],"observation producer")
    must_equal(o[["status"]],"Available","complete observation")
    must_equal(names(o[["observed"]]),"Y","released response only")
    must_equal(names(o[["records"]]),c("B","Y"),"hierarchical graph")
    b <- o[["records"]][["B"]]
    y <- o[["records"]][["Y"]]
    must_equal(as.character(unlist(b[["parents"]])),character(),"latent parent inventory")
    must_equal(as.character(unlist(y[["parents"]])), "B","response parent inventory")
    must_equal(o[["observed"]][["Y"]],y[["result"]],"exact released response")
    must_equal(b[["law"]][["outcome"]][["type"]][["law"]],"Normal","latent law")
    must_equal(y[["law"]][["outcome"]][["type"]][["law"]],"Poisson","conditional law")
    bp <- law_params(b[["law"]])
    yp <- law_params(y[["law"]])
    must_equal(bp[["mean"]],0,"latent mean")
    must_equal(bp[["variance"]],p[["tau"]]^2,"latent variance")
    bs <- sample_rows(b,streams[["B"]],"B",slot,"normal-box-muller-represented-v1")
    ys <- sample_rows(y,streams[["Y"]],"Y",slot,"poisson-inverse-cdf-v1")
    u <- b[["sample"]][["numerators"]]*0x1.000000d00000bp-32
    latent <- p[["tau"]]*sqrt(-2*log(u[[1L]]))*cos(2*pi*u[[2L]])
    B <- values_of(b[["result"]])
    near(B,latent,"independent Normal transform")
    rate <- exp(p[["beta"]]+latent)
    near(yp[["rate"]],rate,"independent conditional Poisson rate")
    Y <- values_of(y[["result"]])
    need(length(Y)==p[["n"]]&&all(Y>=0 & Y==trunc(Y)),"observed count inventory")
    grid <- y[["sample"]][["numerators"]]*0x1.000000d00000bp-32
    cdf <- cumsum(exp((0:max(Y))*log(rate)-rate-lgamma(0:max(Y)+1)))
    below <- c(0,cdf)[Y+1L]
    above <- cdf[Y+1L]
    need(all(below<grid & grid<=above),"independent Poisson inverse CDF brackets")
    need(identical(unlist(y[["result"]][["element_exactness"]],use.names=FALSE),rep(TRUE,length(Y)))&&
        identical(unlist(b[["result"]][["element_exactness"]],use.names=FALSE),FALSE),
        "count and latent exactness roles")

    sh <- r[["shared"]]
    must_equal(as.integer(length(sh)),1L,"one shared producer")
    producer <- sh[[1L]]
    row <- producer[["record"]]
    shared <- row[["ports"]][["average"]]
    must_equal(producer[["sha256"]],hash(row),"shared producer digest")
    must_equal(row[["plan_id"]],r[["plan_id"]],"shared producer plan")
    must_equal(row[["unit"]],unit,"shared producer unit")
    must_equal(row[["observation_sha256"]],obs[["sha256"]],"shared producer observation")
    must_equal(shared[["result_sha256"]],hash(shared[["result"]]),"shared result digest")
    mu <- sum(Y)/length(Y)
    near(values_of(shared[["result"]]),mu,"independent shared mean",0)
    m <- r[["methods"]]
    labels <- c("Mean","Shrink","LogExp")
    must_equal(names(m),vapply(h[["methods"]],f("sl_key_token"),character(1)),"method inventory and order")
    independent <- c(Mean=mu,Shrink=.8*mu,LogExp=if(mu>0)exp(log(mu))else NA_real_)
    method_model <- h[["typed_dependencies"]][[sid]][["methods"]]
    realized <- independent
    for(j in seq_along(m)){
        method <- m[[j]]
        p0 <- method[["outputs"]][["point"]]
        id <- p0[["record"]]
        app <- method[["admission"]][["point"]]
        k <- h[["methods"]][[j]]
        declared <- method_model[[names(m)[[j]]]]
        must_equal(method[["invocation"]],k,"method invocation")
        must_equal(method[["definition"]],declared[["definition"]],"method definition")
        must_equal(method[["unit"]],unit,"method unit")
        must_equal(method[["observation_sha256"]],obs[["sha256"]],"method observation")
        need(length(method[["adapter_fits"]])==0L&&identical(names(method[["shared_inputs"]]),"m"),
            "no fit and one shared input")
        link <- method[["shared_inputs"]][["m"]]
        must_equal(link[["port"]],shared[["port"]],"shared method port link")
        must_equal(link[["producer_sha256"]],producer[["sha256"]],"shared method producer link")
        must_equal(link[["result_sha256"]],shared[["result_sha256"]],"shared method result link")
        must_equal(p0[["sha256"]],hash(id),"output digest")
        must_equal(app[["output_sha256"]],p0[["sha256"]],"admission output digest")
        must_equal(id[["unit"]],unit,"output unit")
        must_equal(app[["unit"]],unit,"admission unit")
        must_equal(id[["plan_id"]],plan[["plan_id"]],"output plan")
        must_equal(id[["role"]],declared[["ports"]][["point"]],"exact method role and target")
        must_equal(app[["role"]],id[["role"]],"admitted method role")
        must_equal(id[["port"]],app[["port"]],"admitted port")
        if(is.na(independent[[j]])){
            must_equal(app[["status"]],"TerminalScientificFailure","all-zero registered terminal outcome")
            must_equal(app[["reason"]],"registered_mathematical_domain","registered terminal reason")
            must_equal(id[["status"]],"Diagnostic","domain computation status")
            result <- id[["result"]]
            need(is.null(result[["outcome"]][["payload"]])&&mu==0&&all(Y==0),
                "proved log zero has no numerical result")
            must_equal(result[["outcome"]][["code"]],"MATHEMATICAL_DOMAIN","exact domain code")
            proof <- app[["terminal_evidence"]]
            w <- proof[["record"]]
            must_equal(proof[["sha256"]],hash(w),"terminal evidence digest")
            must_equal(w[["rule"]],"required_log_nonpositive_r1","registered failure rule")
            must_equal(w[["plan_id"]],r[["plan_id"]],"terminal plan")
            must_equal(w[["unit"]],unit,"terminal unit")
            must_equal(w[["invocation"]],k,"terminal invocation")
            must_equal(w[["definition"]],declared[["definition"]],"terminal definition")
            must_equal(w[["port"]],id[["port"]],"terminal port")
            must_equal(w[["output_sha256"]],p0[["sha256"]],"terminal output")
            must_equal(w[["observation_sha256"]],obs[["sha256"]],"terminal observation")
            must_equal(w[["shared_links_sha256"]],hash(method[["shared_inputs"]]),"terminal shared links")
            guard <- w[["guard"]]
            need(length(Filter(function(x)identical(x,guard),result[["trace"]]))==1L,
                "guard occurrence retained in evaluator trace")
            need(identical(guard[["event"]],"proved_domain_failure")&&
                identical(guard[["details"]][["code"]],"MATHEMATICAL_DOMAIN")&&
                identical(guard[["details"]][["key"]][["id"]],"4:call3:log")&&
                hex_value(guard[["details"]][["bits"]])==0,"required log domain proof")
            text <- rawToChar(native)
            substring <- function(t,span) rawToChar(charToRaw(t)[
                seq.int(span[["byte_start"]]+1L,span[["byte_end"]])])
            must_equal(substring(text,w[["source_span"]]),"exp(log(m))","registered scientific expression span")
            must_equal(substring("exp(log(m))",guard[["span"]]),"log(m)","reached guard span")
        }else{
            must_equal(app[["status"]],"Admitted","available estimate scientific admission")
            must_equal(id[["status"]],"Available","available estimate numerical realization")
            realized[[j]] <- values_of(id[["result"]])
            near(realized[[j]],independent[[j]],paste(labels[[j]],"independent estimator"))
        }
    }
    list(unit=unit,slot=slot,receipt=receipt[["sha256"]],observation=obs[["sha256"]],
        shared=producer[["sha256"]],independent=independent,realized=realized,failed=mu==0,n=p[["n"]],
        latent=B,conditional_rate=yp[["rate"]],responses=Y,streams=rbind(bs,ys),
        minimum_poisson_boundary_gap=min(c(grid-below,above-grid)))
}
