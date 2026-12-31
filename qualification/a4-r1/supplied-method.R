# Called inside the optimizer- and dispatch-guarded supplied qualification.
# These records are in-memory operands only. They are never installed in a
# ledger, published as scientific evidence, or used in the custody run.
supplied_method <- function(l,emit=TRUE) {
    h<-l$context$plan$identity
    reg<-l$context$verified$ir$rho
    model_name<-function(n)if(n==1)"Normal"else"Poisson"
    units<-lapply(seq_len(h$declared_units)-1L,function(slot){
        task<-f("sl_rc2_task_local")(l$context$plan,slot)
        num<-function(n)values(list(outcome=task$premises[[n]]$outcome))
        family<-num("model")
        slope<-num("beta1")
        x<-rep(c(-1,1),each=10L)
        y<-if(family==1)0.5+(0.46875+0.4375*slope)*x+(1-slope)*rep(c(-1,1),10L)else
            rep(c(2*slope,2+2*slope),each=10L)
        m<-l$context$verified$scenarios[[task$unit$scenario]]$methods[[1L]]
        raws<-list(n=20,model=family,x=x,y=y)
        bindings<-lapply(m$inputs,function(q)f("sl_c_binding")(q$expected,authorized=TRUE))
        store<-setNames(lapply(names(bindings),function(n){
            q<-bindings[[n]]$type
            z<-f("sl_a4_realize")(q,as.list(raws[[n]]),"native",paste0("supplied-",n),
                if(q$kind=="array")20L else NULL)
            f("sl_e4_record")(z,exact=rep(TRUE,length(raws[[n]])))
        }),names(bindings))
        state<-list(env=bindings,store=store,dimensions=list(n=f("sl_b_dim_binding")("PositiveInteger",
            task$premises$n$premise,TRUE)))
        state$dimensions$model<-f("sl_b_dim_binding")("PositiveInteger",task$premises$model$premise,TRUE)
        observed<-list(record=list(unit=task$unit,observed=store[c("x","y")]))
        observed$sha256<-hash(observed$record)
        adapters<-Filter(function(b)!is.null(b$adapter)&&!identical(b$active,FALSE),m$locals)
        fits<-setNames(lapply(names(adapters),function(n){
            spec<-adapters[[n]]$adapter
            entry<-h$trusted_adapters[[spec$key]]
            v<-f("sl_regression_validity_local")(entry,x,y)
            full<-entry$formula=="y ~ x"
            rank<-if(full)2L else 1L
            payload<-c(v,list(estimated=entry$estimated,regression=TRUE,host_attempted=FALSE))
            if(v$status=="Available"){
                if(family==1){
                    b<-c(mean(y),if(full)mean(x*y)else 0)
                    se<-sqrt(sum((y-b[[1L]]-b[[2L]]*x)^2)/(20*(20-rank)))
                    ses<-rep(se,rank)
                }else{
                    totals<-c(sum(y[x==-1]),sum(y[x==1]))
                    b<-if(full)c(mean(log(totals/10)),diff(log(totals/10))/2)else c(log(mean(y)),0)
                    ses<-if(full)rep(sqrt(sum(1/totals)/4),2L)else 1/sqrt(sum(y))
                }
                payload$coefficient_bits<-as.list(setNames(vapply(b,f("sl_a4_hex"),character(1)),c("intercept","slope")))
                payload$se_bits<-as.list(setNames(vapply(ses,f("sl_a4_hex"),character(1)),unlist(entry$estimated)))
                payload$diagnostics<-list(rank=rank)
                payload$inference<-f("sl_inf_fit_evidence_local")(entry,payload,x,y,rank,20L-rank)
            }
            a<-list(plan_id=h$plan_id,unit=task$unit,invocation=m$owner,name=n,
                observation_sha256=observed$sha256,entry_sha256=spec$entry_sha256,
                operands_sha256=hash(list(x,y)),fit=payload)
            a$plan_id<-task$plan_id
            list(record=a,sha256=hash(a))
        }),names(adapters))
        method<-f("sl_m1_realize_method_local")(l$context,task,m$owner,NULL,observed$sha256,
            rounded=FALSE,session=list(base=NULL,state=state,links=list()),retained_fits=fits)
        method$admission<-f("sl_m1_admit_method_local")(l$context,task,m$owner,method$outputs,
            observed$sha256,rounded=FALSE,fits=method$adapter_fits)
        if(family==2&&slope==0)check(method$admission$lr_probability$status=="TerminalScientificFailure")
        else for(n in names(method$admission)){
            expected<-if(identical(m$ports[[n]]$active,FALSE))"NotApplicable"else"Admitted"
            check(identical(method$admission[[n]]$status,expected),
                paste(model_name(family),slope,n,method$admission[[n]]$status))
        }
        record<-list(status="Recorded",slot=slot,unit=task$unit,observation=observed,
            methods=setNames(list(method),f("sl_key_token")(m$owner)))
        list(record=record,sha256=hash(record))
    })
    snapshot<-list(terminal=units,status=rep("Recorded",4L),attempts=rep(1L,4L),sequence=8L,tip="supplied-only")
    report<-f("sl_m1_report_local")(l,snapshot)
    rows<-lapply(report$rows,function(row){
        slot<-match(row$scenario,h$scenario_order)
        task<-f("sl_rc2_task_local")(l$context$plan,as.integer(slot-1L))
        family<-values(list(outcome=task$premises$model$outcome))
        beta<-values(list(outcome=task$premises$beta1$outcome))
        cell<-row$cells
        check(cell$WaldFailure$denominator==1L&&cell$WaldFailure$value==as.double(family==2&&beta==0))
        if(family==1&&beta==0){
            check(cell$WaldSize$value==1&&cell$StudentSize$value==0&&
                cell$GaussianCoverageContrast$value==1&&cell$GaussianRejectContrast$value== -1)
        }
        if(family==1&&beta==0.5)check(cell$WaldPower$value==1&&cell$StudentPower$value==1)
        check(is.null(cell$WaldRejectMCSE$value))
        data.frame(scenario=row$scenario,wald_failure=cell$WaldFailure$value,
            wald_rejection_status=cell$WaldReject$status,lr_rejection_status=cell$LRReject$status,
            wald_mcse_status=cell$WaldRejectMCSE$status)
    })
    if(emit)write_tsv(do.call(rbind,rows),"SUPPLIED_METHOD_AND_REPORT.tsv")
    invisible(list(units=units,report=report))
}
