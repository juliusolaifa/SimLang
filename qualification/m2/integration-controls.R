
# Q05/Q07/Q10: an equal-valued legitimate producer and nominal associations.
rb <- sl_read(file.path(root,"qualification","m2","ReboundBivariateMoments.siml"))
rb_name <- "ReboundBivariateMoments"
rb_ir <- sl_m2_compile(rb,namespace,revision,rb_name)
need(length(rb_ir$ir$B$M)==2L&&!identical(rb_ir$ir$s,ir$ir$s))
lifecycle <- fn("sl_m1_lifecycle_local")(rb,namespace,revision,rb_name,m2=TRUE)
rb_ledger <- file.path(evidence,"rebound-ledger")
rb_exec <- function(action,slots=NULL,retry=FALSE,reason=NULL)
    sl_m2_execute(rb,namespace,revision,rb_name,rb_ledger,action,slots,retry,reason)
initial <- rb_exec("start")
started <- fn("sl_c5_event_append_local")(rb_ledger,lifecycle$context$plan,initial,"begin",0L,1L,
    list(retry=FALSE),lifecycle$validator)
need(started$status[[1L]]=="Running")
refuse(rb_exec("run",1L),"LEDGER_SELECTION")
interrupted <- rb_exec("recover",reason="controlled_interruption")
need(interrupted$status[[1L]]=="Interrupted"&&interrupted$attempts[[1L]]==1L)
retried <- rb_exec("run",0L,retry=TRUE)
need(retried$status[[1L]]=="Recorded"&&retried$attempts[[1L]]==2L)
refuse(rb_exec("run",0L),"LEDGER_SELECTION")
invisible(rb_exec("run",c(3L,1L,2L)))
rb_state <- rb_exec("audit",0:3)
need(sum(rb_state$attempts)==5L&&length(rb_state$terminal)==4L)
need(identical(retried$terminal[[1L]],fn("sl_m1_unit_local")(lifecycle$context,0L)))
for(i in 1:4){
    a <- state$terminal[[i]]$record
    b <- rb_state$terminal[[i]]$record
    need(identical(a$observation$sample$numerators,b$observation$sample$numerators))
    for(j in 1:2){
        m <- a$methods[[j]]
        n <- b$methods[[j]]
        need(identical(m$executor,n$executor)&&identical(n$executor,"m1-common-w1c-r1"))
        need(!identical(m$invocation,n$invocation)&&!identical(m$definition,n$definition))
        need(identical(n$observation_sha256,b$observation$receipt_sha256))
        need(identical(method_values(m,"estimate"),method_values(n,"estimate")))
        fail <- function()fn("sl_m1_port_check_local")(ctx,
            fn("sl_m1_task_local")(p,as.integer(i-1L)),m$invocation,"estimate",
            n$outputs$estimate,a$observation$receipt_sha256)
        refuse(fail(),"OUTPUT_PORT_IDENTITY")
    }
}
wrong <- cov$outputs
wrong$standard_error$record$role$qualifiers$estimator <- methods[[1L]]$outputs$estimate$record$port
wrong$standard_error$sha256 <- fn("sl_w1e4_hash")(wrong$standard_error$record)
refuse(admit(cov,wrong),"OUTPUT_PORT_IDENTITY")
wrong <- cov$outputs
wrong$standard_error$record$result$outcome$payload$shape <- list(1L,3L)
wrong$standard_error$sha256 <- fn("sl_w1e4_hash")(wrong$standard_error$record)
refuse(admit(cov,wrong),"M2_REPRESENTATION")
wrong <- cov$outputs
wrong$estimate$record$procedure$definition$revision <- "stale"
wrong$estimate$sha256 <- fn("sl_w1e4_hash")(wrong$estimate$record)
refuse(admit(cov,wrong),"M1_PORT_CUSTODY")
wrong <- cov$outputs
wrong$estimate$record$role$identity$key$revision <- "stale"
wrong$estimate$sha256 <- fn("sl_w1e4_hash")(wrong$estimate$record)
refuse(admit(cov,wrong),"OUTPUT_PORT_IDENTITY")
wrong <- cov$outputs
wrong$standard_error$record$procedure$witness$axes$se_order <- list("11","22","12")
wrong$standard_error$sha256 <- fn("sl_w1e4_hash")(wrong$standard_error$record)
refuse(admit(cov,wrong),"M1_PORT_CUSTODY")

# An independently registered target and producer with equal payloads.
clone <- fn("sl_key")("target","m2-equal-truth-control",revision)
tk <- cov$outputs$estimate$record$role$identity$key
reg0 <- fn("sl_reg_add")(reg,fn("sl_record")(clone,fn("sl_d_target_get")(reg,tk)))
expected <- scenario$evaluations[[2L]]
same_values <- cells(snapshot)[[2L]]$reference
equal_id <- fn("sl_d_instance")(reg0,clone,list(),expected$truth$identity$scope)
equal_reference <- fn("sl_d_role")(reg0,"Truth",equal_id,expected$truth$carrier)
refuse(fn("sl_d_relation")(reg0,"error",expected$estimate,equal_reference,expected$reference),"TARGET_ALIGNMENT")
wrong_reference <- same_values
wrong_reference$record$target <- equal_id
wrong_reference$record$role <- equal_reference
wrong_reference$sha256 <- fn("sl_w1e4_hash")(wrong_reference$record)
need(identical(same_values$record$outcome,wrong_reference$record$outcome))
refuse(fn("sl_m2_structured_error_local")(ctx,expected,cov$outputs$estimate,cov$admission$estimate,
       wrong_reference,same_values),"M2_ERROR_CUSTODY")
duplicate_key <- fn("sl_key")("method","m2-equal-producer-control",revision)
reg0 <- fn("sl_reg_add")(reg0,fn("sl_record")(duplicate_key,fn("sl_reg_get")(reg,cov$invocation,"method")$payload))
equal_producer <- cov$outputs$estimate
role <- equal_producer$record$role
role$qualifiers$port <- fn("sl_d_port")(reg0,duplicate_key,"estimate")
equal_producer$record$role <- fn("sl_d_role")(reg0,"Estimate",role$identity,role$carrier,role$qualifiers)
equal_producer$record$port <- role$qualifiers$port
equal_producer$sha256 <- fn("sl_w1e4_hash")(equal_producer$record)
need(identical(equal_producer$record$result,cov$outputs$estimate$record$result))
refuse(fn("sl_c3_output_port_view")(reg0,cov$outputs$estimate$record$role,equal_producer$record,task$unit),
       "OUTPUT_PORT_IDENTITY")

# Q02/Q06/Q10–Q12: source, information, host and scientific scope.
refuse(compile(bytes(sub("matrix([[1, 0], [0, 1]])) : n","matrix([[2, 0], [0, 1]])) : n",text,fixed=TRUE))),
       "M2_GENERATOR")
refuse(compile(bytes(sub("m1 = mean(Z[:, 1])","m1 = reference(T)",text,fixed=TRUE))),"M2_PROCEDURE")
refuse(fn("sl_m1_access_local")(ctx,methods[[1L]]$invocation,"reference_request"),"M1_ACCESS")
refuse(compile(bytes(sub("output estimate : Estimate(T) = vector([m1, m2])",
    "output region : ConfidenceSet(T) = interval(m1, m2)",text,fixed=TRUE))),"M2_PROCEDURE")
refuse(compile(bytes(sub("m1 = mean(Z[:, 1])","m1 = mean(Z[:, 2])",text,fixed=TRUE))),"M2_PROCEDURE")
refuse(compile(bytes(sub("uncertainty = none","uncertainty = delta",text,fixed=TRUE))),"M2_UNCERTAINTY")
refuse(sl_m2_execute(src,namespace,revision,study,ledger,"dispatch"),"M1_ACTION")
refuse(sl_m2_execute(src,namespace,revision,study,ledger,"start"),"LEDGER_PATH")
refuse(sl_m2_execute(src,namespace,"stale-r2",study,ledger,"restore"),"LEDGER_HEADER")
refuse(sl_m2_execute(bytes(paste0(text,"\n# alternate source bytes\n")),namespace,revision,study,
    ledger,"restore"),"LEDGER_HEADER")
wrong_order <- observations[[1L]]
wrong_order$sample$payload$order <- "column-major"
wrong_order$identity$sample_sha256 <- fn("sl_w1e4_hash")(wrong_order$sample)
wrong_order$receipt_sha256 <- fn("sl_w1e4_hash")(wrong_order$identity)
refuse(check_observation(0L,wrong_order),"M2_OBSERVATION_CARRIER")

# Q13/Q14: missing evidence and independently retained exact anchors.
directory <- file.path(evidence,"final-anchor")
dir.create(directory)
anchor <- sl_m2_export(src,namespace,revision,study,ledger,directory)
need(identical(sl_m2_inspect_export(src,namespace,revision,study,directory,anchor),snapshot))
bad_anchor <- anchor
bad_anchor$snapshot_id <- paste(rep("0",64),collapse="")
refuse(sl_m2_inspect_export(src,namespace,revision,study,directory,bad_anchor),"SEAL_IDENTITY")
bad_anchor <- anchor
bad_anchor$sha256 <- paste(rep("0",64),collapse="")
refuse(sl_m2_inspect_export(src,namespace,revision,study,directory,bad_anchor),"SEAL_DIGEST")
seal <- readRDS(file.path(directory,paste0(anchor$label,".rds")))
l <- fn("sl_m1_lifecycle_local")(src,namespace,revision,study,m2=TRUE)
bad <- seal
bad$report$rows[[1L]]$cells[[1L]]$denominator <- 3L
refuse(fn("sl_m1_verify_export_local")(l,bad),"M1_EXPORT_CUSTODY")
bad <- seal
bad$events <- bad$events[-2L]
refuse(fn("sl_m1_verify_export_local")(l,bad),"SEAL_FILES")
need(identical(execute("audit",0:3),state))
need(identical(report(),snapshot))
need(identical(checkpoint_anchor$label,anchor$label)&&!identical(checkpoint_anchor$sha256,anchor$sha256))

# Evidence tables are derived from accepted results and retained independently.
rows <- list()
for(variant in c("original","rebound")){
    s0 <- if(variant=="original")state else rb_state
    for(item in s0$terminal)for(m in item$record$methods)for(name in names(m$outputs)){
        row <- m$outputs[[name]]
        a <- m$admission[[name]]
        rows[[length(rows)+1L]] <- data.frame(variant=variant,unit=item$record$unit$replicate,
            executor=m$executor,producer=fn("sl_key_token")(m$invocation),definition=fn("sl_key_token")(m$definition),
            observation=m$observation_sha256,port=name,output_sha256=row$sha256,
            status=a$status,membership=a$membership,
            coordinates=paste(if(name=="standard_error")a$axes$se_order else a$axes$order,collapse=","),
            values=paste(format(method_values(m,name),digits=17L,trim=TRUE),collapse=","))
    }
}
utils::write.table(do.call(rbind,rows),file.path(evidence,"shared-realization.tsv"),row.names=FALSE,sep="\t",quote=FALSE)
saveRDS(list(original=snapshot,rebound=sl_m2_report(rb,namespace,revision,rb_name,rb_ledger),
    checkpoint=checkpoint_anchor,anchor=anchor),file.path(evidence,"verified-reports.rds"))
file.copy(file, file.path(evidence,"approved-native.siml"))
file.copy(file.path(root,"qualification","m2","ReboundBivariateMoments.siml"),file.path(evidence,"rebound-native.siml"))
writeLines(oracle_out,file.path(evidence,"independent-cmrg-and-normal.tsv"))
writeLines(psd_text,file.path(evidence,"independent-psd.tsv"))
need(identical(RNGkind(),rng_before)&&identical(rng_seed(),seed_before))
q <- data.frame(control=sprintf("Q%02d",1:16),
    disposition=c(rep("PASS",15L),"SEE_INDEPENDENT_REGRESSION_JOBS"),
    exercised=c("static authority and revision","exact chosen law and fixed roster","allocation and unit custody",
        "observation axes and carrier","wrong equal targets and producers","information and host refusal",
        "carrier and exact SE association","independent PSD and partial outputs","zero SE disposition",
        "stale source target and procedure","coordinate alias and alignment","unsupported regions and uncertainty",
        "incomplete cohort and explicit recovery","anchors, event prefix and audit","renamed and rebound expression path",
        "M1 and affected Phase 5 qualification receipts"))
utils::write.table(q,file.path(evidence,"Q01-Q16.tsv"),row.names=FALSE,sep="\t",quote=FALSE)
cat("M2F PASS: Q01–Q15 control groups, original and rebound authenticated studies, interruption and sealed replay; Q16 in regression jobs",
    "\nEvidence:",evidence,"\n")
