source(file.path(commandArgs(TRUE)[[1L]],"qualification/a1-r1/helpers.R"))
normal <- fixture("1",2L,"Normal(location, 1)")
p <- policy(1,2,primitives=4)
get_models <- function(s,p) {
    ctx<-context(s,p)$context
    sid<-ctx$plan$identity$scenario_order[[1L]]
    ports<-lapply(ctx$verified$scenarios[[sid]]$methods,function(m)m$ports[[1L]]$role$qualifiers$port)
    unname(lapply(ports,function(port)f("sl_rc3_affine_model_local")(ctx,sid,port)))
}
model <- get_models(normal,p)
check(length(model)==2L&&!any(vapply(model,is.null,logical(1))),str(model,max.level=2))
check(identical(model[[1L]]$basis,model[[2L]]$basis)&&identical(model[[1L]]$slope,c(1,1))&&
    identical(model[[2L]]$slope,c(1,2))&&identical(model[[2L]]$offset,c(1,4)))
renamed <- raw_source(gsub("Shared","Auxiliary",rawToChar(normal),fixed=TRUE))
renamed <- replace_source(renamed,"0.5 * v","0.125 * v")
renamed <- replace_source(renamed,"z + 0.25","z - 0.125")
proof <- get_models(renamed,p)[[2L]]
check(identical(proof$slope,c(1,8))&&identical(proof$offset,c(-1,8)))
direct <- replace_source(normal,"input v : ℝ","input v : ℝ(1)")
direct <- replace_source(direct,"Estimate(T) = v","Estimate(T) = mean(v)")
direct <- replace_source(direct,"First = Average(v = Shared.avg","First = Average(v = observed.X")
check(identical(get_models(direct,p)[[1L]]$slope,c(1,1)))
contextual <- replace_source(normal,"location : ℝ = 1 }","location : ℝ = 1\n        scale : ℝ = 0.5\n        public(scale)\n    }")
contextual <- replace_source(contextual,"method Transformed {","method Transformed {\n    input multiplier : ℝ")
contextual <- replace_source(contextual,"0.5 * v","multiplier * v")
contextual <- replace_source(contextual,"Transformed(v = Shared.avg, T = targets.T)",
    "Transformed(v = Shared.avg, multiplier = context.scale, T = targets.T)")
check(identical(get_models(contextual,p)[[2L]]$slope,c(1,2)))
check(is.null(get_models(replace_source(normal,"0.5 * v","v * v"),p)[[2L]]))
check(all(vapply(get_models(fixture("1",2L,"StudentT(3)"),policy(1,2,primitives=2)),is.null,logical(1))))
check(all(vapply(get_models(fixture("1",2L,"Normal(location, 2000000)"),p),is.null,logical(1))))
refused(replace_source(normal,"mean(X)","mean(X) + location"),p,"RC1_SHARED_ACCESS")
refused(replace_source(normal,"paired_difference(B, A)","paired_difference(B, U)"),p,"RC3_EVALUATION_ORDER")
conditioned<-fixture("1",2L,"Normal(latent, 1)",prefix="        latent ~ Normal(location, 1)\n")
conditioned<-replace_source(conditioned,"X ~ Normal(latent, 1)","X | latent ~ Normal(latent, 1)")
check(all(vapply(get_models(conditioned,policy(1,2,streams=4,obs=4,primitives=8,per_unit=2)),is.null,logical(1))))
distinct<-replace_source(normal,"observe(X)","Y ~ Normal(location, 1) : 1\n        observe(X, Y)")
distinct<-replace_source(distinct,"method Second = Transformed(v = Shared.avg",
    "operation Other { output avg : ℝ = mean(Y) }\n    method Second = Transformed(v = Other.avg")
different<-get_models(distinct,policy(1,2,streams=4,obs=4,primitives=8,shared=4,per_unit=2))
check(all(!vapply(different,is.null,logical(1)))&&!identical(different[[1L]]$basis,different[[2L]]$basis))

# Independent fixed-vector reference: no receipts, generation or admission.
center<-c(-2,0,1,4)
affine<-0.5*center+0.25
shifted<-center+0.25
units<-paste0("unit-",seq_along(center))
column<-function(x)list(errors=x,units=units,roster=units,recorded=length(units))
cell<-list(evaluation=list(kind="evaluation",id="bias",revision="r1"))
expected<-function(x){
    H<-cbind(x,x^2)
    J<-diag(c(1,1/(2*sqrt(mean(x^2)))))
    c(sqrt(diag(J%*%cov(H)%*%t(J)/length(x))),sqrt(var(x^2)/length(x)))
}
for(x in list(center,affine,shifted)){
    got<-vapply(c("bias","rmse","mse"),function(k){
        r<-f("sl_rc3_scalar_preview_local")(column(x),cell,k)
        check(r$status=="ConditionalNumericalPreviewAvailable")
        r$mcse
    },numeric(1))
    near(got,expected(x))
}
large<-1e12+c(0,2,4,8)
# The legacy scale-before-centering kernel has arithmetic error proportional
# to its large common scale. Check that bound and the centered kernel separately.
near(f("sl_rc3_scalar_preview_local")(column(large),cell,"bias")$mcse,sqrt(var(large)/4),
    tol=4*.Machine$double.eps*max(abs(large))/sqrt(var(large)/4))
large_joint<-f("sl_c4_joint_moments")(list(large),units,units,"error","error",4L)
near(large_joint$physical_covariance[1L,1L],var(large))
delta<-f("sl_rc3_affine_pair_preview_local")(column(affine),column(center))
check(delta$status=="ConditionalNumericalPreviewAvailable"&&!delta$scientific_admission)
near(delta$mcse,sqrt(var(affine-center)/4))
delta<-f("sl_rc3_affine_pair_preview_local")(column(shifted),column(center))
check(delta$status=="ConditionalNumericalPreviewAvailable"&&!delta$population_zero_variance_established)
near(delta$mcse,0)
check(f("sl_rc3_scalar_preview_local")(column(rep(0,4)),cell,"rmse")$status=="NonregularObservedZeroRMSE")
check(f("sl_rc3_scalar_preview_local")(column(rep(2e200,4)),cell,"mse")$status=="NumericalUnavailable")
check(f("sl_rc3_scalar_preview_local")(column(c(NA,2,3,4)),cell,"bias")$status=="NumericalUnavailable")
check(f("sl_rc3_scalar_preview_local")(column(1),cell,"bias")$status=="InsufficientReplications")
wrong<-column(affine);wrong$units<-rev(units)
refuse(f("sl_rc3_affine_pair_preview_local")(wrong,column(center)),"CONTRIBUTION_ALIGNMENT")
saveRDS(list(models=model,example=c(center_bias=mean(center),affine_bias=mean(affine)),
    independent=expected(affine)),file.path(out,"applicability-reference.rds"))
passes("applicability")
