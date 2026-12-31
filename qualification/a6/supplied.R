supplied_gates <- function(life,contexts,plans,nreps){
    g <- "supplied"
    work[["supplied"]] <- TRUE
    on.exit({work[["supplied"]] <- FALSE})
    # Fixed arrays for arithmetic only. The generator walk receives values
    # from this fixture and returns no stochastic sampling receipt.
    arrays <- lapply(0:15,function(slot){
        1 + (slot-7)/16 + ((1:10)-5.5)/8
    })
    retained <- vector("list",16L)
    reports <- vector("list",3L)
    rows <- list()
    joint_rows <- list()
    by_stage <- c(0L,nreps)
    targets <- c("Mean","Shrink")
    for(i in 1:3){
        ctx <- contexts[[i]]
        plan <- plans[[i]]
        h <- plan[["identity"]]
        sid <- h[["scenario_order"]][[1L]]
        prior <- by_stage[[i]]
        n <- nreps[[i]]
        prior_bytes <- serialize(head(retained,prior),NULL,version=2)
        for(j in seq.int(prior+1L,n)){
            task <- f("sl_rc2_task_local")(plan,j-1L)
            supply <- function(law,stream,name){
                eq(g,name,"X","only the registered observation supplied")
                eq(g,stream,task[["streams"]][["X"]],"same immutable stream descriptor")
                d <- law[["outcome"]][["payload"]][["rc2"]]
                eq(g,law[["outcome"]][["type"]][["law"]],"Normal","qualified generator law")
                decoded <- f("sl_rc2_law_values_local")(d)
                near(g,c(decoded[["mean"]],decoded[["variance"]]),c(1,1),"represented Normal mean and variance")
                eq(g,d[["profile"]][["algorithm"]],"normal-box-muller-represented-v1","registered Normal transform")
                ty <- stream[["type"]]
                v <- f("sl_a4_realize")(ty,as.list(arrays[[j]]),"native","a6 supplied operand",
                    f("sl_c4_shape")(ty))
                list(result=f("sl_e4_record")(v,exact=rep(TRUE,10L)),sample=NULL)
            }
            walked <- f("sl_rc2_generator_walk_local")(ctx,task,supply)
            need(g,!walked[["halt"]]&&identical(names(walked[["records"]]),"X"),"verified generated-operand route")
            x <- walked[["store"]][["X"]]
            eq(g,f("sl_c4_values")(x[["outcome"]]),arrays[[j]],"exact fixed input array")
            obs <- list(unit=task[["unit"]],plan_id=task[["plan_id"]],producer=h[["generator"]],
                observed=list(X=x),records=walked[["records"]],status="Available")
            obs <- list(record=obs,sha256=hash(obs))
            shared <- f("sl_rc1_shared_realize_local")(ctx,task,NULL,obs[["sha256"]],observation=obs)
            need(g,length(shared)==1L,"one shared mean")
            keys <- h[["methods"]]
            methods <- list()
            benchmarks <- mean(arrays[[j]])*c(1,0.8)
            for(m in seq_along(keys)){
                key <- keys[[m]]
                token <- f("sl_key_token")(key)
                expected <- ctx[["verified"]][["scenarios"]][[sid]][["methods"]][[token]]
                session <- f("sl_rc2_method_session_local")(ctx,task,key,expected,obs,shared)
                near(g,f("sl_c4_values")(session[["state"]][["store"]][["statistic"]][["outcome"]]),benchmarks[[1L]],"shared mean at the consuming formal")
                value <- f("sl_m1_realize_method_local")(ctx,task,key,NULL,obs[["sha256"]],rounded=TRUE,session=session)
                value[["admission"]] <- f("sl_m1_admit_method_local")(ctx,task,key,value[["outputs"]],
                    obs[["sha256"]],rounded=TRUE,session=session)
                eq(g,value[["admission"]][["point"]][["status"]],"Admitted","typed supplied estimate port")
                eq(g,value[["shared_inputs"]][["statistic"]][["producer_sha256"]],shared[[1L]][["sha256"]],"exact producer instance")
                actual <- value[["outputs"]][["point"]][["record"]][["result"]][["outcome"]]
                near(g,f("sl_c4_values")(actual),benchmarks[[m]],"independent estimator formula")
                methods[[token]] <- value
            }
            # An isolated report reducer input. It is deliberately not a
            # production RC2 receipt, and never enters a seal or ledger.
            r <- list(schema="A6-supplied-projection-probe",unit=task[["unit"]],plan_id=task[["plan_id"]],
                observation=obs,shared=shared,methods=methods,status="SuppliedOnly")
            retained[[j]] <- list(record=r,sha256=hash(r))
        }
        eq(g,serialize(head(retained,prior),NULL,version=2),prior_bytes,"supplied prefix bytes unchanged")
        state <- f("sl_c5_event_base")(life[[i]][["header"]])
        state[["status"]][] <- "Recorded"
        state[["terminal"]] <- head(retained,n)
        report <- f("sl_m1_report_local")(life[[i]],state)
        need(g,unique_names(report),"unique report fields in supplied preview")
        reports[[i]] <- report
        cell <- report[["rows"]][[1L]][["cells"]]
        eq(g,length(cell),14L,"all native evaluation cells")
        eq(g,report[["identity"]][["receipt_versions"]],lapply(head(retained,n),`[[`,"sha256"),"same supplied contribution identity in combined reducer")
        if(i>1L){
            prev_cell <- reports[[i-1L]][["rows"]][[1L]][["cells"]]
            for(metric in c("MeanBias","MeanMSE","MeanRMSE","ShrinkBias","ShrinkMSE","ShrinkRMSE")){
                prefix <- function(x)lapply(x[["contributions"]],function(y)y[c("unit","status","value","output_sha256")])
                eq(g,head(prefix(cell[[metric]]),prior),prefix(prev_cell[[metric]]),"prior contribution version and identity preserved")
            }
        }
        means <- vapply(head(arrays,n),mean,numeric(1))
        estimate <- cbind(Mean=means,Shrink=0.8*means)
        roster <- lapply(head(retained,n),function(x)x[["record"]][["unit"]])
        keys <- vapply(roster,hash,character(1))
        for(target in targets){
            e <- estimate[,target]-1
            q <- e^2
            points <- c(Bias=mean(e),MSE=mean(q),RMSE=sqrt(mean(q)))
            der <- diag(c(1,1/(2*sqrt(mean(q)))))
            joint <- der %*% cov(cbind(e,q)) %*% der / n
            ses <- c(Bias=sd(e)/sqrt(n),MSE=sd(q)/sqrt(n),RMSE=sqrt(joint[[2L,2L]]))
            for(metric in names(points)){
                name <- paste0(target,metric)
                native <- cell[[name]]
                observer <- cell[[paste0(name,"MCSE")]]
                eq(g,native[["status"]],"Available","supplied point reducer")
                eq(g,native[["denominator"]],n,"complete combined-cohort denominator")
                eq(g,lapply(native[["contributions"]],`[[`,"unit"),roster,"aligned complete roster")
                near(g,native[["value"]],points[[metric]],"base R point arithmetic")
                eq(g,observer[["status"]],"Withheld","supplied operands do not establish delivered iid draws")
                eq(g,observer[["reason"]],"registered_affine_model_unestablished","honest supplied MCSE status")
                preview <- f("sl_rc3_scalar_preview_local")(list(errors=e,units=keys,roster=keys,recorded=n),
                    native,tolower(metric))
                eq(g,preview[["status"]],"ConditionalNumericalPreviewAvailable","native MCSE numerical kernel")
                near(g,preview[["mcse"]],ses[[metric]],"independent MCSE for the combined contributions")
                if(metric=="Bias"){
                    actual_joint <- preview[["joint"]][["physical"]][c("bias","rmse"),c("bias","rmse")]
                    near(g,actual_joint,joint,"independent delta covariance including cross term")
                    joint_rows[[length(joint_rows)+1L]] <- data.frame(stage=i,n=n,estimator=target,
                        native_bias_rmse_covariance=actual_joint[[1L,2L]],base_r_bias_rmse_covariance=joint[[1L,2L]])
                }
                rows[[length(rows)+1L]] <- data.frame(stage=i,n=n,evaluation=name,
                    native_point=native[["value"]],base_r_point=points[[metric]],
                    native_mcse_preview=preview[["mcse"]],base_r_mcse=ses[[metric]],
                    native_report_mcse=observer[["status"]])
            }
        }
        d <- estimate[,"Shrink"]-estimate[,"Mean"]
        native <- cell[["ShrinkMinusMean"]]
        near(g,native[["value"]],mean(d),"paired difference from common observations")
        eq(g,native[["denominator"]],n,"same paired denominator")
        pair <- cell[["ShrinkMinusMeanMCSE"]]
        eq(g,pair[["status"]],"Withheld","paired MCSE requires actual law receipts")
        pair_preview <- f("sl_rc3_affine_pair_preview_local")(
            list(errors=estimate[,"Shrink"]-1,units=keys,roster=keys,recorded=n),
            list(errors=estimate[,"Mean"]-1,units=keys,roster=keys,recorded=n))
        near(g,pair_preview[["mcse"]],sd(d)/sqrt(n),"paired MCSE includes dependence")
        rows[[length(rows)+1L]] <- data.frame(stage=i,n=n,evaluation="ShrinkMinusMean",
            native_point=native[["value"]],base_r_point=mean(d),native_mcse_preview=pair_preview[["mcse"]],
            base_r_mcse=sd(d)/sqrt(n),native_report_mcse=pair[["status"]])
    }
    eq(g,work[["shared"]],16L,"no repeated supplied shared work")
    eq(g,work[["methods"]],32L,"no repeated supplied method work")
    tsv(do.call(rbind,rows),"supplied-combined-cohort.tsv")
    tsv(do.call(rbind,joint_rows),"supplied-joint-mcse.tsv")
    save(list(scope="supplied_only_no_stochastic_or_sealed_receipt",observations=arrays,
        fixtures=retained,reports=reports),"supplied-reducer-probes.rds")
}
