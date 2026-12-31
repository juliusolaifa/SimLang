args<-commandArgs(TRUE)
stopifnot(length(args)%in%c(2L,3L))
root<-normalizePath(args[[1L]])
library(SimLang,lib.loc=normalizePath(args[[2L]]))
deterministic<-length(args)==3L&&identical(args[[3L]],"deterministic")
stopifnot(length(args)==2L||deterministic)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
profile<-fn("sl_installed_profile")()
capability<-"common_probability";namespace<-"RC2Native";revision<-"r1"
counts<-setNames(integer(11),paste0("Q",1:11))
check<-function(g,ok){
    counts[[g]]<<-counts[[g]]+1L
    if(!isTRUE(ok))stop(sprintf("RC2 %s assertion %d failed: %s",g,counts[[g]],
        paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE)
}
near<-function(g,x,y,tol=2e-12)check(g,isTRUE(all.equal(as.double(x),as.double(y),tolerance=tol)))
kernel_counts<-new.env(parent=emptyenv())
kernel<-function(name,...){
    k<-kernel_counts[[name]]
    kernel_counts[[name]]<-if(is.null(k))1L else k+1L
    fn(name)(...)
}
eval_expr<-function(s)kernel("sl_e4_core",s,profile,list(),list(),"rc2-independent",rc2=TRUE)
value<-function(r)fn("sl_c4_values")(r$outcome)
law<-function(s){
    r<-eval_expr(s)
    check("Q3",identical(r$status,"Available")&&isFALSE(r$outcome$payload$sampling_authorized))
    r$outcome
}
getq<-function(D,query,x=NULL)kernel("sl_rc2_law_query_local",D,query,x)
needq<-function(g,D,query,expected,x=NULL,tol=2e-12){
    r<-getq(D,query,x)
    check(g,identical(r$status,"Available"))
    near(g,r$value,expected,tol)
}
off<-function(g,r,status,code=NULL)check(g,identical(r$status,status)&&
    (is.null(code)||identical(r$code,code)||identical(r$outcome$code,code)||
    identical(r$outcome$reasons[[1L]]$code,code)))
sha<-function(x)digest::digest(x,algo="sha256",serialize=FALSE)
# Independently compute exact modular products by doubling. The reference
# uses neither the implementation splitter nor any host RNG state.
reference_stream<-function(start,n){
    product<-function(a,b,m){
        acc<-0
        while(b>0){
            if(b%%2==1)acc<-(acc+a)%%m
            a<-(a+a)%%m
            b<-floor(b/2)
        }
        acc
    }
    m1<-4294967087;m2<-4294944443
    s<-start
    z<-numeric(n)
    for(i in seq_len(n)){
        x<-(product(s[[2L]],1403580,m1)-product(s[[1L]],810728,m1))%%m1
        y<-(product(s[[6L]],527612,m2)-product(s[[4L]],1370589,m2))%%m2
        s<-c(s[[2L]],s[[3L]],x,s[[5L]],s[[6L]],y)
        z[[i]]<-if(x>y)x-y else x-y+m1
    }
    list(numerators=z,state=s)
}
before<-if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) .Random.seed else NULL
kind<-RNGkind()

profiles<-fn("sl_rc2_sampler_profiles")()
caps<-sl_capabilities()
check("Q1",length(getNamespaceExports("SimLang"))==38L)
check("Q1",identical(names(profiles),c("Normal","Bernoulli","PointMass","StudentT",
    "MVNormal","Binomial","Poisson","Uniform","Exponential")))
check("Q1",identical(caps$validation[[capability]]$execution_scope,"bounded_explicit_serial_probability_graph"))
for(n in names(profiles)){
    r<-caps$operation_realizations[[fn("sl_i3_path")("call",n)]]
    check("Q1",identical(r$key,profiles[[n]]$key)&&
        identical(r$registered_sampling$rc2_represented,profiles[[n]])&&
        length(r$deterministic_law_operations)>0L&&!r$dispatch_authorized)
}
for(n in c("Gamma","IndependentPoisson")){
    r<-caps$operation_realizations[[fn("sl_i3_path")("call",n)]]
    check("Q1",r$mathematically_recognized&&is.null(r$registered_sampling$rc2_represented))
}
check("Q1",!caps$operation_realizations[[fn("sl_i3_path")("call","sd")]]$common_method_expression&&
    caps$operation_realizations[[fn("sl_i3_path")("call","sd")]]$common_probability_expression)
check("Q1",identical(fn("sl_c2_sampler_profile")("student_t3")$algorithm,"student-t3-four-independent-normal-ratio-r1"))

near("Q2",value(eval_expr("exp(log(2)) + sqrt(9) - abs(-2)")),3)
near("Q2",value(eval_expr("trace(matrix([[1,2],[3,4]]) @ transpose(matrix([[1,2],[3,4]])))")),30)
near("Q2",value(eval_expr("matrix([[1,2],[3,4]])[:, 2] + 2")),c(4,6))
near("Q2",value(eval_expr("sum(i^2, over = i, domain = indices(vector([0,0,0])))")),14)
near("Q2",value(eval_expr("product(i, over = i, domain = indices(vector([0,0,0])))")),6)
near("Q2",value(eval_expr("sum(i, over = i, domain = indices(zero(0)))")),0)
near("Q2",value(eval_expr("product(i, over = i, domain = indices(zero(0)))")),1)
near("Q2",value(eval_expr("mean(vector([1,2,4])) + sd(vector([1,2,3]))")),10/3)
near("Q2",kernel("sl_rc2_variance_local",c(1,2,4))$value,7/3)
near("Q2",value(eval_expr("det(matrix([[1,0.5],[0.5,1]]))")),0.75)
near("Q2",value(eval_expr("inverse(matrix([[1,0.5],[0.5,1]]))")),c(4/3,-2/3,-2/3,4/3))
near("Q2",kernel("sl_rc2_linear_local",matrix(c(2,1,1,3),2),"solve",c(5,5))$value,c(2,1))
off("Q11",kernel("sl_rc2_linear_local",matrix(c(1,1,1,1+2^-45),2),"inverse"),"Unavailable","UNRESOLVED_NONSINGULARITY")
off("Q11",kernel("sl_rc2_linear_local",diag(17),"inverse"),"Unavailable","LINEAR_RESOURCE")
off("Q11",kernel("sl_rc2_variance_local",1),"Diagnostic","SAMPLE_VARIANCE_DOMAIN")
off("Q11",eval_expr("sd(vector([1]))"),"Diagnostic","MATHEMATICAL_DOMAIN")
off("Q11",eval_expr("exp(1000)"),"Unavailable")

normal<-law("Normal(0,0.1)")
check("Q3",identical(normal$payload$rc2$evidence$variance$operands[[1L]]$source,"0.1")&&
    identical(normal$payload$rc2$evidence$variance$exact[[1L]],FALSE))
near("Q3",fn("sl_rc2_law_values_local")(normal$payload$rc2)$variance,0.1,0)
off("Q3",eval_expr("Bernoulli(1 - 1e-20)"),"Unavailable","PARAMETER_BOUNDARY_UNRESOLVED")
off("Q3",eval_expr("Binomial(2.1, 0.5)"),"Diagnostic")
off("Q11",eval_expr("Normal(0,0)"),"Diagnostic","MATHEMATICAL_DOMAIN")
off("Q11",eval_expr("Uniform(2,1)"),"Diagnostic","ORDERED_ENDPOINTS")
off("Q11",eval_expr("Poisson(2000)"),"Unavailable","RC2_LAW_NUMERICAL_SCOPE")
off("Q11",eval_expr("Gamma(1,1)"),"Unavailable","RC2_LAW_UNQUALIFIED")

D<-list(Normal=normal,Bernoulli=law("Bernoulli(0.25)"),PointMass=law("PointMass(-2)"),
    StudentT=law("StudentT(1)"),MVNormal=law("MVNormal(vector([1,-1]), matrix([[1,0.5],[0.5,1]]))"),
    Binomial=law("Binomial(4,0.5)"),Poisson=law("Poisson(2)"),Uniform=law("Uniform(-1,1)"),
    Exponential=law("Exponential(2)"))
uniforms<-list(Normal=c(exp(-0.5),0.5),Bernoulli=0.125,PointMass=numeric(),
    StudentT=0.75,MVNormal=c(exp(-0.5),0.5,exp(-0.5),0.25),Binomial=0.5,
    Poisson=0.5,Uniform=0.75,Exponential=0.5)
transforms<-list(Normal=-sqrt(0.1),Bernoulli=1,PointMass=-2,StudentT=1,MVNormal=c(0,-1.5),
    Binomial=2,Poisson=2,Uniform=0.5,Exponential=log(2)/2)
for(n in names(D)){
    r<-kernel("sl_rc2_transform_local",D[[n]],uniforms[[n]])
    check("Q4",identical(r$status,"Available")&&identical(r$algorithm,profiles[[n]]$algorithm))
    near("Q4",r$value,transforms[[n]],3e-11)
}
ends<-list(law("Bernoulli(0)"),law("Bernoulli(1)"),law("Binomial(0,0.25)"),
    law("Binomial(5,1)"),law("Poisson(0)"),law("PointMass(1)"))
for(i in seq_along(ends)){
    z<-ends[[i]]
    check("Q4",identical(z$payload$rc2$steps,0L))
    near("Q4",kernel("sl_rc2_transform_local",z,numeric())$value,c(0,1,0,5,0,1)[[i]])
}
means<-list(Normal=0,Bernoulli=0.25,PointMass=-2,MVNormal=c(1,-1),Binomial=2,Poisson=2,Uniform=0,Exponential=0.5)
variances<-list(Normal=0.1,Bernoulli=3/16,PointMass=0,Binomial=1,Poisson=2,Uniform=1/3,Exponential=0.25)
for(n in names(means))needq("Q5",D[[n]],"mean",means[[n]])
for(n in names(variances))needq("Q5",D[[n]],"variance",variances[[n]])
for(n in setdiff(names(D),c("MVNormal","Normal","PointMass")))
    needq("Q5",D[[n]],"quantile",if(n=="Bernoulli")0 else transforms[[n]],uniforms[[n]][[1]],tol=3e-11)
needq("Q5",normal,"quantile",0,0.5)
needq("Q5",D$PointMass,"quantile",-2,0.75)
measures<-list(Normal=c(0,1/sqrt(2*pi*0.1),0.5),
    Bernoulli=c(1,0.25,1),PointMass=c(-2,1,1),StudentT=c(0,1/pi,0.5),
    Binomial=c(2,6/16,11/16),Poisson=c(1,2*exp(-2),3*exp(-2)),
    Uniform=c(0,0.5,0.5),Exponential=c(0,2,0))
for(n in names(measures)){
    z<-measures[[n]]
    needq("Q5",D[[n]],if(n%in%c("Bernoulli","PointMass","Binomial","Poisson"))"mass"else"density",z[2],z[1])
    needq("Q5",D[[n]],"cdf",z[3],z[1])
}
off("Q5",getq(D$StudentT,"mean"),"Diagnostic","MOMENT_NOT_FINITE")
off("Q5",getq(law("StudentT(2)"),"variance"),"Diagnostic","MOMENT_NOT_FINITE")
off("Q5",getq(law("StudentT(4)"),"fourth_raw_moment"),"Diagnostic","MOMENT_NOT_FINITE")
needq("Q5",law("StudentT(6)"),"fourth_raw_moment",13.5)
needq("Q5",D$MVNormal,"covariance",c(1,0.5,0.5,1))
needq("Q5",D$MVNormal,"density",1/(2*pi*sqrt(0.75)),c(1,-1))
near("Q5",value(eval_expr("quantile(Uniform(0, 2), 0.75)")),1.5)

singular<-law("MVNormal(vector([1,-1]), matrix([[1,1],[1,1]]))")
rank_zero<-law("MVNormal(vector([1,-1]), matrix([[0,0],[0,0]]))")
check("Q6",singular$payload$rc2$factor$rank==1L&&singular$payload$rc2$steps==2L)
check("Q6",rank_zero$payload$rc2$factor$rank==0L&&rank_zero$payload$rc2$steps==0L)
near("Q6",kernel("sl_rc2_transform_local",singular,c(exp(-0.5),0.5))$value,c(0,-2))
near("Q6",kernel("sl_rc2_transform_local",rank_zero,numeric())$value,c(1,-1))
off("Q6",getq(singular,"density",c(1,-1)),"Diagnostic","SINGULAR_LAW_DENSITY")
off("Q11",eval_expr("MVNormal(vector([0,0]),matrix([[1,2],[2,1]]))"),"Diagnostic","COVARIANCE_NOT_PSD")
off("Q11",eval_expr("MVNormal(vector([0,0]),matrix([[1,0.5],[0.25,1]]))"),"Diagnostic","COVARIANCE_NOT_PSD")
off("Q11",eval_expr("MVNormal(vector([0,0]),matrix([[1,0.1],[0.1,1]]))"),"Unavailable","COVARIANCE_MEMBERSHIP_UNRESOLVED")
for(n in 1:4){
    M<-matrix(0.25,n,n);diag(M)<-1
    z<-kernel("sl_rc2_covariance_local",M)
    check("Q6",identical(z$status,"Available")&&z$rank==n)
    near("Q6",tcrossprod(z$value),M)
}
off("Q11",kernel("sl_rc2_covariance_local",diag(5)),"Unavailable","COVARIANCE_RESOURCE")

entries<-fn("sl_rc2_adapter_registry_local")()
x<-rep(c(0,1),each=6)
yb<-c(0,0,0,0,1,1,0,0,1,1,1,1)
yp<-c(1,1,1,2,2,2,2,2,2,4,4,4)
for(n in c("binomial","poisson")){
    y<-if(n=="binomial")yb else yp
    r<-kernel("sl_w3d3_fit_local",entries[[n]],x,y)
    check("Q9",identical(r$status,"Available")&&isTRUE(r$diagnostics$converged)&&!r$scientific_admission)
    p0<-mean(y[x==0]);p1<-mean(y[x==1])
    near("Q9",fn("sl_a4_unhex")(r$estimate_bits),
        if(n=="binomial")log(p1/(1-p1))-log(p0/(1-p0))else log(p1/p0),2e-9)
    z<-kernel("sl_w3d3_fit_local",entries[[n]],rep(1.0,12),y)
    check("Q11",identical(z$reason,"rank_deficient_design"))
    invalid<-if(n=="binomial")replace(y,1L,2)else replace(y,1L,-1)
    check("Q11",identical(kernel("sl_w3d3_fit_local",entries[[n]],x,invalid)$reason,"glm_response_domain"))
}
for(n in c("lm","rlm")){
    r<-kernel("sl_w3d3_fit_local",entries[[n]],as.double(seq_len(8L)),c(1,4,5,9,9,13,13,17))
    check("Q9",identical(r$status,"Available"))
}
sep<-kernel("sl_w3d3_fit_local",entries$binomial,x,x)
check("Q11",sep$status!="Available")

fixtures<-c(normal=2L,bernoulli=2L,pointmass=2L,student=2L,mvnormal=2L,binomial=2L,poisson=2L,
    uniform=2L,exponential=2L,conditional=2L,binary=2L,count=2L)
load<-function(n)sl_read(file.path(root,"qualification","rc2",paste0(n,".siml")))
mutate<-function(src,a,b)charToRaw(enc2utf8(sub(a,b,rawToChar(src),fixed=TRUE)))
refuse<-function(s,code){
    q<-sl_validate(s,namespace,revision,capability)
    check("Q11",identical(q$status,"ContractRefused")&&identical(q$diagnostics[[1L]]$code,code))
}
refuse(mutate(load("conditional"),"X | U","X"),"GENERATOR_PARENTS")
refuse(mutate(load("conditional"),"observed.X","observed.U"),"TEMPLATE_SOURCE")
refuse(mutate(load("binary"),'link = "logit"','link = "probit"'),"RC2_ADAPTER_CONFIGURATION")
refuse(mutate(load("binary"),"stats::glm","base::eval"),"RC2_ADAPTER_CONTRACT")

if(!deterministic){
    .rc2_counts<-new.env(parent=emptyenv())
    .rc2_counts$draws<-0L;.rc2_counts$primitive<-0L;.rc2_counts$fit<-0L
    invisible(trace("sl_rc2_sample_local",where=ns,print=FALSE,tracer=quote({
        z<-get(".rc2_counts",.GlobalEnv);z$draws<-z$draws+1L;z$primitive<-z$primitive+D$payload$rc2$steps*count
    })))
    invisible(trace("sl_rc2_fit_from_state_local",where=ns,print=FALSE,tracer=quote({
        z<-get(".rc2_counts",.GlobalEnv);z$fit<-z$fit+1L
    })))
}
out<-file.path(getwd(),"rc2-evidence")
dir.create(out,showWarnings=FALSE)
operation_rows<-lapply(caps$operation_realizations,function(r)data.frame(
    form=r$signature$form,operation=r$signature$id,revision=r$key$revision,
    mathematical_recognition=r$mathematically_recognized,
    numerical_realization=if(is.null(r$numerical_realization))"unqualified"else r$numerical_realization,
    rc1_expression=r$common_method_expression,rc2_expression=r$common_probability_expression,
    represented_preview=r$represented_preview,scientific_admission=r$scientific_admission))
write.table(do.call(rbind,operation_rows),file.path(out,"operation-inventory.tsv"),
    sep="\t",row.names=FALSE,quote=FALSE)
law_rows<-lapply(names(profiles),function(n){
    r<-profiles[[n]]
    ops<-fn("sl_rc2_law_operations_local")(n)
    data.frame(law=n,revision=r$key$revision,algorithm=r$algorithm,
        upper_primitive_steps=r$bound_per_sample,qualified_operations=paste(names(ops),collapse=","),
        operation_conditions=paste(unlist(ops,use.names=FALSE),collapse=","))
})
write.table(do.call(rbind,law_rows),file.path(out,"law-conformance.tsv"),
    sep="\t",row.names=FALSE,quote=FALSE)
accounting<-list();refs<-list()
for(n in names(fixtures)){
    src<-load(n)
    cat("RC2 FIXTURE PREFLIGHT",n,"\n");flush.console()
    c0<-sl_compile(src,namespace,revision,capability=capability)
    l<-fn("sl_rc2_lifecycle_local")(src,namespace,revision)
    p<-l$context$plan
    check("Q10",identical(c0$schema,"SimLang-RC2-static-v1")&&!c0$runnable&&!c0$dispatch_authorized&&
        identical(p$identity$source_sha256,sha(src))&&!p$dispatch_authorized)
    check("Q7",identical(p$identity$declared_units,fixtures[[n]])&&
        identical(p$identity$declared_streams,fixtures[[n]]*p$identity$streams_per_unit))
    check("Q7",all(vapply(p$identity$allocation$records,function(row)
        row$request$address$role=="data"&&isFALSE(row$state_realized),logical(1))))
    labels<-list(src,NULL,NULL,namespace,revision,capability,paste0("results/rc2-",n),paste0("rc2-",n),
        file.path(out,paste0("ledger-",n)))
    begin<-do.call(sl_execute,c(labels,action="start"))
    check("Q10",identical(begin$recorded,0L))
    report<-do.call(sl_report,labels)
    check("Q10",all(vapply(report$rows,function(r)identical(r$cells$Bias$status,"Withheld"),logical(1))))
    if(n=="conditional"){
        g<-fn("sl_reg_get")(c0$ir$rho,c0$ir$B$G[[1]],"generator")$payload
        check("Q8",identical(g$observation_names,list("X","Y"))&&
            identical(g$draws$X$parents,list("U"))&&identical(g$draws$Y$parents,list("U")))
        check("Q8",identical(p$identity$streams_per_unit,3L))
    }
    if(deterministic)next
    d0<-.rc2_counts$draws;primitive_before<-.rc2_counts$primitive;a0<-.rc2_counts$fit
    result<-do.call(sl_execute,c(labels,action="run",list(slots=if(n=="conditional")1:0 else 0:1)))
    check("Q10",identical(result$recorded,2L))
    state<-fn("sl_c5_event_scan_local")(labels[[9L]],p,l$header,l$validator)
    report<-do.call(sl_report,labels)
    check("Q10",identical(report$identity$prefix_tip,state$tip)&&
        identical(report$snapshot_id,fn("sl_w1e4_hash")(report$identity)))
    expected<-vector("list",2L)
    for(i in seq_along(state$terminal)){
        unit<-state$terminal[[i]]$record;r<-unit$observation$record
        method<-unit$methods[[1L]];side<-method$admission$point
        x<-value(r$observed$X)
        estimate<-switch(n,mvnormal=mean(matrix(x,ncol=2L,byrow=TRUE)[,1L]),
            conditional=mean(x)+mean(value(r$observed$Y)),
            binary={y<-value(r$observed$Y);q<-mean(y[x==1]);p0<-mean(y[x==0]);log(q/(1-q))-log(p0/(1-p0))},
            count={y<-value(r$observed$Y);log(mean(y[x==1]))-log(mean(y[x==0]))},
            mean(x))
        near(if(n%in%c("binary","count"))"Q9"else"Q10",value(method$outputs$point$record$result),estimate,2e-8)
        check("Q10",identical(side$status,"Admitted")&&!side$ideal_law_exactness&&
            identical(method$observation_sha256,unit$observation$sha256))
        for(k in names(r$records)){
            a<-r$records[[k]]
            if(is.null(a$sample))next
            s<-a$sample
            check("Q7",s$primitive_steps==length(s$numerators)&&s$cursor$used==s$primitive_steps)
            # Pure replay of retained supplied grid operands. This makes no
            # sampler call and does not create a scientific unit.
            D0<-a$law$outcome
            per<-D0$payload$rc2$steps
            replayed<-lapply(seq_len(s$count),function(i){
                ix<-(i-1L)*per+seq_len(per)
                kernel("sl_rc2_transform_local",D0,as.double(s$numerators[ix]/(4294967087+1)),s$numerators[ix])
            })
            check("Q7",all(vapply(replayed,function(v)v$status=="Available",logical(1))))
            near("Q7",unlist(lapply(replayed,`[[`,"value")),value(a$result))
            independent<-reference_stream(s$start$state,s$primitive_steps)
            check("Q7",identical(s$numerators,independent$numerators)&&identical(s$cursor$state,independent$state))
        }
        if(n=="conditional"){
            U<-value(r$records$U$result)
            check("Q8",identical(names(r$observed),c("X","Y"))&&
                !any(vapply(report$rows,function(row)"U"%in%names(row$cells),logical(1))))
            near("Q8",fn("sl_rc2_law_values_local")(r$records$X$law$outcome$payload$rc2)$rate,1+U)
            near("Q8",fn("sl_rc2_law_values_local")(r$records$Y$law$outcome$payload$rc2)$mean,1+U)
            if(i==1L){
                forged<-state$terminal[[i]]
                forged$record$observation$record$producer$id<-"numerically-equal-wrong-producer"
                forged$record$observation$sha256<-fn("sl_w1e4_hash")(forged$record$observation$record)
                forged$sha256<-fn("sl_w1e4_hash")(forged$record)
                err<-tryCatch(fn("sl_rc2_receipt_check_local")(l$context,0L,forged),error=identity)
                check("Q11",inherits(err,"error")&&identical(err$code,"RC2_RECEIPT_CUSTODY"))
            }
        }
        if(n%in%c("binary","count")){
            fit<-method$adapter_fits$fit
            check("Q9",identical(fit$record$fit$status,"Available")&&
                identical(fit$record$observation_sha256,unit$observation$sha256)&&
                identical(method$outputs$point$record$result$proof$fit_sha256,fit$sha256))
        }
        expected[[i]]<-estimate
        refs[[length(refs)+1L]]<-data.frame(fixture=n,slot=i-1L,scenario=unit$unit$scenario,
            source_sha256=sha(src),observation_sha256=unit$observation$sha256,
            estimate_reference=estimate,estimate=value(method$outputs$point$record$result))
    }
    target<-switch(n,normal=0,bernoulli=.25,pointmass=-2,student=0,mvnormal=1,
        binomial=2,poisson=2,uniform=0,exponential=.5,conditional=3,binary=0,count=0)
    for(row in report$rows){
        slots<-which(vapply(state$terminal,function(t)t$record$unit$scenario==row$scenario,logical(1)))
        near("Q10",row$cells$Bias$value,mean(unlist(expected[slots]))-target,2e-8)
        check("Q10",row$cells$Bias$denominator==length(slots))
    }
    accounting[[n]]<-data.frame(fixture=n,logical_units=2L,generator_calls=.rc2_counts$draws-d0,
        primitive_calls=.rc2_counts$primitive-primitive_before,independent_reference_primitives=.rc2_counts$primitive-primitive_before,
        adapter_calls=.rc2_counts$fit-a0,transform_replays=sum(vapply(state$terminal,function(t)
            sum(vapply(t$record$observation$record$records,function(r)
                if(is.null(r$sample))0L else r$sample$count,integer(1))),integer(1))),
        explicit_unit_replays=0L,retries=0L)
    saveRDS(list(plan=p,report=report),file.path(out,paste0(n,"-results.rds")))
}
if(!deterministic){
    untrace("sl_rc2_sample_local",where=ns)
    untrace("sl_rc2_fit_from_state_local",where=ns)
    a<-do.call(rbind,accounting)
    check("Q7",sum(a$logical_units)==24L&&sum(a$generator_calls)==32L&&sum(a$adapter_calls)==4L)
    write.table(a,file.path(out,"computation.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
    k<-names(as.list(kernel_counts))
    write.table(data.frame(kernel=k,calls=unlist(as.list(kernel_counts)[k],use.names=FALSE)),
        file.path(out,"kernel-evaluations.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
    write.table(do.call(rbind,refs),file.path(out,"independent-references.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
}
check("Q7",identical(before,if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)).Random.seed else NULL)&&identical(kind,RNGkind()))
for(k in names(counts))cat(sprintf("RC2 %s %s PASS; %d focused assertions\n",k,
    if(deterministic)"DETERMINISTIC"else"NATIVE",counts[[k]]))
