a<-commandArgs(TRUE)
stopifnot(length(a)%in%2:3)
root<-normalizePath(a[[1L]])
library(SimLang,lib.loc=normalizePath(a[[2L]]))
static<-length(a)==3L
order_control<-!static||identical(a[[3L]],"deterministic")
stopifnot(!static||a[[3L]]%in%c("preflight","deterministic"))
ns<-asNamespace("SimLang")
f<-function(n)get(n,ns)
q<-setNames(integer(10L),paste0("Q",1:10))
check<-function(g,ok,...){
    q[[g]]<<-q[[g]]+1L
    if(!isTRUE(ok))stop(sprintf("RC4 %s assertion %d failed: %s %s",g,q[[g]],
        paste(deparse(substitute(ok)),collapse=" "),paste(...,collapse=" ")),call.=FALSE)
}
near<-function(g,x,y,tol=2e-7)check(g,length(x)==length(y)&&
    all(abs(x-y)<=tol*pmax(1,abs(y))))
refuse<-function(g,expr,code){
    err<-tryCatch(force(expr),error=identity)
    check(g,inherits(err,"error")&&identical(err$code,code),c(err$code,err$message))
}
hash<-f("sl_w1e4_hash")
text<-function(s)enc2utf8(rawToChar(s))
bytes<-function(s)charToRaw(enc2utf8(s))
edit<-function(s,x,y)bytes(sub(x,y,text(s),fixed=TRUE))
name<-"rc4-qualification"
rev<-"r1"
cap<-"common_probability"
store<-"results/rc4-integrated"
label<-"rc4-integrated"
src<-sl_read(system.file("examples","rc4","IntegratedStudy.siml",package="SimLang",mustWork=TRUE))
out<-file.path(getwd(),"rc4-evidence")
dir.create(out,showWarnings=FALSE)
budget<-read.delim(file.path(root,"qualification/rc4/COMPUTATION_PLAN.tsv"))
validate<-function(src0)sl_validate(src0,name,rev,cap)
life<-function(src0)f("sl_rc2_lifecycle_local")(src0,name,rev)
args0<-list(src,NULL,NULL,name,rev,cap,store,label)
execute<-function(path,action,...)do.call(sl_execute,c(args0,list(path=path,action=action,...)))
report<-function(path)do.call(sl_report,c(args0,list(path=path)))
snapshot<-function(seal,action,...)do.call(sl_snapshot,c(args0,list(seal_store=seal,action=action,...)))

caps<-sl_capabilities()
check("Q1",length(getNamespaceExports("SimLang"))==38L)
check("Q1",length(f("sl_c2_catalog")())==55L&&length(f("sl_c2_rc2s_signatures")())==8L)
check("Q1",!any(vapply(caps$operation_realizations,function(r)identical(r$signature$id,"covariance_factor"),logical(1))))
check("Q1",length(f("sl_rc2_sampler_profiles")())==9L)
check("Q1",identical(read.delim(system.file("provenance","specification-revisions.tsv",package="SimLang"))$revision,
    c("v0.4.1","v0.5.0-rc8 plus adopted editorial revision","v1.0.0")))
check("Q1",sum(budget$primitive_transitions[1:2])==411L&&sum(budget$fit_calls[1:2])==3L)

v<-validate(src)
check("Q2",identical(v$status,"ProspectivePlanValidated"),unlist(v$diagnostics))
l<-life(src);ctx<-l$context;plan<-ctx$plan;h<-plan$identity
sc<-h$scenario_order[[1L]]
check("Q2",length(ctx$verified$scenarios[[sc]]$operations)==1L&&h$declared_streams==8L&&h$declared_units==2L)
check("Q2",setequal(names(ctx$verified$scenarios[[sc]]$observed),c("Z","X","Y")))
check("Q2",h$config$capacity==16L&&sum(vapply(h$blocks[[1L]]$streams,function(s)s$request_template$budget,integer(1)))==137L)
check("Q2",identical(unlist(ctx$entries$Z$parents,use.names=FALSE),"gate"))
check("Q3",!v$dispatch_authorized&&!plan$dispatch_authorized&&!plan$registered_state_realized)
bound<-do.call(sl_bind_requests,args0)
check("Q3",bound$status=="RequestsBound"&&!bound$filesystem_action&&!bound$request$dispatch_authorized&&
    identical(bound$request$plan_id,plan$plan_id))
check("Q3",do.call(sl_bind_requests,replace(args0,7L,list("wrong")))$status=="RequestRefused")
vv<-validate(edit(src,"mean(Z)","gate + 0.0"))
check("Q4",vv$status=="ContractRefused"&&identical(vv$diagnostics[[1L]]$code,"RC1_SHARED_ACCESS"))
vv<-validate(edit(src,"observe(Z, X, Y)","observe(Z, X)"))
check("Q4",vv$status=="ContractRefused")
check("Q4",!"gate"%in%names(ctx$verified$scenarios[[sc]]$observed))

entries<-f("sl_rc2_adapter_registry_local")()
fit_entry<-entries$binomial_cloglog
check("Q5",identical(fit_entry$link,"cloglog")&&identical(fit_entry$family,"binomial")&&
    !identical(hash(fit_entry),hash(entries$binomial))&&identical(fit_entry$version,as.character(packageVersion("stats"))))
vv<-validate(edit(src,'link = "cloglog"','link = "probit"'))
check("Q5",vv$status=="ContractRefused"&&identical(vv$diagnostics[[1L]]$code,"RC2_ADAPTER_CONFIGURATION"))
vv<-validate(edit(src,'RFormula("y ~ x")','RFormula("y ~ poly(x, 2)")'))
check("Q5",vv$status=="ContractRefused"&&identical(vv$diagnostics[[1L]]$code,"RC2_ADAPTER_CONTRACT"))
wrong<-fit_entry;wrong$revision<-"wrong"
refuse("Q5",f("sl_w3d3_fit_local")(wrong,rep(0:1+0,each=4),rep(0:1+0,4)),"RC2_ADAPTER_REGISTRY")
ranked<-f("sl_w3d3_fit_local")(fit_entry,rep(0,4),c(0,1,0,1))
check("Q5",ranked$status=="TerminalScientificFailure"&&ranked$reason=="rank_deficient_design"&&
    !ranked$scientific_admission)

changed<-edit(src,"LocationMCSE = mcse(LocationBias)","LocationMAE = mae(Second.point)")
changed<-edit(changed,"table(LocationBias, SlopeBias, LocationMCSE)","table(LocationBias, SlopeBias, LocationMAE)")
grown<-edit(changed,"replicates = 2","replicates = 3")
dst<-life(grown)$context
check("Q7",identical(f("sl_rc4_extension_definition_local")(ctx),f("sl_rc4_extension_definition_local")(dst)))
check("Q7",f("sl_5a_extension")(h$allocation,dst$plan$identity$allocation))
check("Q7",!f("sl_5a_extension")(h$allocation,life(edit(grown,"seed = 2049","seed = 2050"))$context$plan$identity$allocation))
variant<-bytes(gsub("Summary","Auxiliary",gsub("IntegratedLifecycle","AnotherLifecycle",text(src),fixed=TRUE),fixed=TRUE))
variant<-edit(variant,"mean(Z)","mean(x = Z)")
check("Q9",validate(variant)$status=="ProspectivePlanValidated")
check("Q9",!identical(life(variant)$context$plan$plan_id,plan$plan_id))

path<-file.path(out,"origin")
sealed<-file.path(out,"seals")
restored<-file.path(out,"continued")
dir.create(sealed)
check("Q3",execute(path,"start")$recorded==0L)
initial<-report(path)
check("Q8",all(vapply(initial$rows[[1L]]$cells,function(c)c$status=="Withheld",logical(1))))
check("Q8",is.null(initial$rows[[1L]]$cells$LocationBias$denominator))
anchor0<-snapshot(sealed,"seal",path=path)
check("Q6",identical(snapshot(sealed,"restore",anchor=anchor0),initial))
check("Q6",identical(snapshot(sealed,"continue",path=restored,anchor=anchor0),initial))
refuse("Q6",snapshot(sealed,"continue",path=restored,anchor=anchor0),"RC4_SNAPSHOT_PATH")
bad<-anchor0;bad$sha256<-strrep("0",64)
refuse("Q6",snapshot(sealed,"restore",anchor=bad),"SEAL_DIGEST")
dir.create(damaged<-file.path(out,"damaged-seal"))
damaged_file<-file.path(damaged,paste0(label,".rds"))
sealed_bytes<-readBin(file.path(sealed,paste0(label,".rds")),"raw",n=1048576L)
sealed_bytes[[length(sealed_bytes)]]<-as.raw(bitwXor(as.integer(tail(sealed_bytes,1L)),1L))
writeBin(sealed_bytes,damaged_file)
refuse("Q6",snapshot(damaged,"restore",anchor=anchor0),"SEAL_DIGEST")
refuse("Q6",do.call(sl_snapshot,c(replace(args0,1L,list(edit(src,"seed = 2049","seed = 2050"))),
    list(seal_store=sealed,action="restore",anchor=anchor0))),"SEAL_HEADER")
extend<-function(s=changed,slots=integer(),path=NULL,anchor=anchor0,revision=rev,origin=src,seals=sealed)
    sl_extend(origin,s,NULL,NULL,name,rev,revision,store,store,label,"extend_retained",
        destination_slots=slots,origin_snapshot_label=label,origin_path=seals,origin_checkpoint_anchor=anchor,
        capability=cap,path=path)
z<-extend()
check("Q7",z$recorded==0L&&z$reused==0L&&z$report$rows[[1L]]$cells$LocationMAE$status=="Withheld")
refuse("Q7",extend(revision="other"),"RC4_EXTENSION_REVISION")
refuse("Q7",extend(s=edit(changed,"location : ℝ = 1.5","location : ℝ = 2")),"RC4_EXTENSION_COMPATIBILITY")
refuse("Q7",extend(s=grown,slots=0L,path=file.path(out,"forbidden")),"RC4_EXTENSION_SLOTS")
refuse("Q7",extend(s=edit(changed,"replicates = 2","replicates = 1")),"RC4_EXTENSION_ALLOCATION")
refuse("Q7",extend(anchor=bad),"SEAL_DIGEST")
refuse("Q6",execute(restored,"run",slots=0L,retry=TRUE),"LEDGER_SELECTION")

.rc4_counters<-new.env(parent=emptyenv())
limits<-c(sl_5b_step=if(static)0L else sum(budget$primitive_transitions[1:2]),
    sl_rc2_sample_local=(if(static)0L else sum(budget$draw_calls[1:2]))+
        (if(order_control)budget$draw_calls[4L] else 0L),
    sl_rc2_fit_from_state_local=if(static)0L else sum(budget$fit_calls[1:2]),
    sl_rc1_shared_realize_local=(if(static)0L else 3L)+(if(order_control)4L else 0L))
for(n in c("sl_5b_step","sl_rc2_sample_local","sl_rc2_fit_from_state_local","sl_rc1_shared_realize_local")){
    .rc4_counters[[n]]<-0L
    tracer<-substitute({
        rc4_meter<-get(".rc4_counters",.GlobalEnv)
        stopifnot(rc4_meter[[entry]]<maximum)
        rc4_meter[[entry]]<-rc4_meter[[entry]]+1L
    },list(entry=n,maximum=limits[[n]]))
    suppressMessages(trace(n,tracer=tracer,where=ns,print=FALSE))
}
account<-function(){
    z<-.rc4_counters
    c(draws=z$sl_rc2_sample_local,transitions=z$sl_5b_step,fits=z$sl_rc2_fit_from_state_local,
        shared=z$sl_rc1_shared_realize_local)
}
if(!static){
    r<-execute(path,"run",slots=1L)
    cat("RC4 COMPUTATION after first native slot",account(),"\n")
    check("Q3",r$recorded==1L&&identical(r$state$status,c("Pending","Recorded")),r$state$status)
    dir.create(sealed1<-file.path(out,"partial-seal"))
    anchor1<-snapshot(sealed1,"seal",path=path)
    continued<-file.path(out,"resumed-stochastic")
    check("Q6",identical(snapshot(sealed1,"continue",path=continued,anchor=anchor1),report(path)))
    r1<-execute(continued,"restore")$state
    invisible(f("sl_c5_event_append_local")(continued,plan,r1,"begin",0L,1L,list(retry=FALSE),l$validator))
    check("Q6",execute(continued,"recover",reason="interrupted_before_science")$counts[["Interrupted"]]==1L)
    refuse("Q6",execute(continued,"run",slots=0L),"LEDGER_SELECTION")
    r<-execute(continued,"run",slots=0L,retry=TRUE)
    cat("RC4 COMPUTATION after continuation",account(),"\n")
    check("Q6",r$recorded==2L&&r$attempts==3L&&identical(r$state$terminal[[2L]],r1$terminal[[2L]])&&
        identical(unname(account()),c(8L,274L,2L,2L)))
    refuse("Q6",execute(continued,"run",slots=1L),"LEDGER_SELECTION")
    receipts<-r$state$terminal
    completed<-report(continued)
    saveRDS(list(plan=plan,report=completed),file.path(out,"origin-plan-report.rds"))
    dir.create(sealed2<-file.path(out,"complete-seal"))
    anchor2<-snapshot(sealed2,"seal",path=continued)
    saveRDS(anchor2,file.path(out,"origin-anchor.rds"))
    inspect<-do.call(sl_inspect_report,c(args0,list(seal_store=sealed2,snapshot_anchor=anchor2)))
    check("Q8",inspect$status=="CompleteRecorded"&&identical(inspect$rows[[1L]]$cells$LocationBias$record,
        completed$rows[[1L]]$cells$LocationBias))
    conflict<-receipts[[1L]]
    conflict$record$methods[[1L]]$shared_inputs[[1L]]$producer_sha256<-strrep("0",64)
    conflict$sha256<-hash(conflict$record)
    refuse("Q4",l$validator(conflict,plan,0L),"RC1_SHARED_CUSTODY")
    refuse("Q6",l$validator(receipts[[2L]],plan,0L),"RC2_RECEIPT_CUSTODY")
    conflict<-receipts[[1L]]
    conflict$record$observation$record$observed$gate<-conflict$record$observation$record$records$gate$result
    conflict$record$observation$sha256<-hash(conflict$record$observation$record)
    conflict$sha256<-hash(conflict$record)
    refuse("Q4",l$validator(conflict,plan,0L),"RC2_OBSERVATION_CUSTODY")

    calc<-function(unit){
        obs<-unit$record$observation$record
        value<-function(n)f("sl_c4_values")(obs$observed[[n]]$outcome)
        x<-value("X");y<-value("Y");z<-value("Z")
        p<-vapply(0:1,function(k)sum(y[x==k])/sum(x==k),numeric(1))
        check("Q5",all(p>0&p<1))
        beta<-diff(log(-log1p(-p)))
        location<-sum(z)/length(z)
        shared<-unit$record$shared[[1L]]
        near("Q4",f("sl_c4_values")(shared$record$ports$average$result$outcome),location)
        for(m in unit$record$methods){
            check("Q4",m$admission$point$status=="Admitted"&&identical(m$observation_sha256,unit$record$observation$sha256))
            fit<-length(m$adapter_fits)>0L
            near(if(fit)"Q5"else"Q4",f("sl_c4_values")(m$outputs$point$record$result$outcome),if(fit)beta else location)
            if(fit)check("Q5",identical(m$adapter_fits[[1L]]$record$entry_sha256,hash(fit_entry)))else
                check("Q4",identical(m$shared_inputs[[1L]]$producer_sha256,shared$sha256))
        }
        c(location=location-1.5,slope=beta)
    }
    ref<-vapply(receipts,calc,numeric(2))
    near("Q8",completed$rows[[1L]]$cells$LocationBias$value,mean(ref[1L,]))
    near("Q8",completed$rows[[1L]]$cells$SlopeBias$value,mean(ref[2L,]))
    check("Q8",completed$rows[[1L]]$cells$LocationMCSE$status=="Withheld")
    reeval<-extend(anchor=anchor2,seals=sealed2)
    near("Q8",reeval$report$rows[[1L]]$cells$LocationMAE$value,mean(abs(ref[1L,])))
    check("Q7",reeval$reused==2L&&identical(unname(account()),c(8L,274L,2L,2L)))
    appended<-file.path(out,"appended")
    ext<-extend(s=grown,slots=2L,path=appended,anchor=anchor2,seals=sealed2)
    cat("RC4 COMPUTATION after append",account(),"\n")
    new<-f("sl_c5_event_scan_local")(appended,dst$plan,life(grown)$header,life(grown)$validator)$terminal[[3L]]
    full<-cbind(ref,calc(new))
    near("Q8",ext$report$rows[[1L]]$cells$LocationMAE$value,mean(abs(full[1L,])))
    near("Q8",ext$report$rows[[1L]]$cells$SlopeBias$value,mean(full[2L,]))
    check("Q7",ext$reused==2L&&ext$recorded==3L&&
        identical(ext$custody$origin_receipts,lapply(receipts,function(y)y$sha256))&&
        identical(unname(account()),c(12L,411L,3L,3L)))
    check("Q7",identical(extend(s=grown,path=appended,anchor=anchor2,seals=sealed2),ext))
    saveRDS(list(extension=ext,evaluation=reeval,reference=full,plan=dst$plan),file.path(out,"extension.rds"))
    write.table(t(full),file.path(out,"independent-contributions.tsv"),sep="\t",quote=FALSE)
}

if(order_control){
    fixed<-edit(src,"gate ~ Bernoulli(0.5)","gate ~ PointMass(0)")
    fixed<-edit(fixed,"Normal(center, 1)","PointMass(center)")
    fixed<-bytes(gsub("Bernoulli(0.5) : n","PointMass(0) : n",text(fixed),fixed=TRUE))
    fixed<-edit(fixed,"    method Fit = CloglogSlope(count = context.n, x = observed.X, y = observed.Y, slope = targets.slope)\n","")
    fixed<-edit(fixed,"        SlopeBias = bias(Fit.point)\n","")
    fixed<-edit(fixed,"table(LocationBias, SlopeBias, LocationMCSE)","table(LocationBias, LocationMCSE)")
    fixed_args<-replace(args0,1L,list(fixed))
    exercise<-function(path,slots){
        invisible(do.call(sl_execute,c(fixed_args,list(path=path,action="start"))))
        state<-do.call(sl_execute,c(fixed_args,list(path=path,action="run",slots=slots)))
        view<-do.call(sl_report,c(fixed_args,list(path=path)))
        list(state=state,view=view)
    }
    one<-exercise(file.path(out,"forward"),0:1)
    two<-exercise(file.path(out,"reverse"),1:0)
    check("Q9",one$state$recorded==2L&&two$state$recorded==2L&&
        identical(one$state$state$terminal,two$state$state$terminal))
    check("Q9",!identical(one$view$snapshot_id,two$view$snapshot_id)&&identical(one$view$rows,two$view$rows))
    near("Q9",one$view$rows[[1L]]$cells$LocationBias$value,-0.5)
    saveRDS(list(forward=one$view,reverse=two$view),file.path(out,"execution-order.rds"))
}

doc<-readLines(system.file("library-reference","SimLang-Standard-Library-Reference.md",package="SimLang",mustWork=TRUE))
check("Q10",all(vapply(c('link = "cloglog"','operation Summary','mcse(LocationBias)'),
    function(x)any(grepl(x,doc,fixed=TRUE))&&grepl(x,text(src),fixed=TRUE),logical(1))))
counts<-account()
expected_counts<-if(static)c(0L,0L,0L,0L)else c(12L,411L,3L,3L)
if(order_control)expected_counts<-expected_counts+c(16L,0L,0L,4L)
check("Q10",identical(unname(counts),expected_counts))
accounting<-data.frame(mode=if(static)"preflight"else"native",new_stochastic_units=if(static)0L else 3L,
    generator_calls=unname(counts[["draws"]]),primitive_transitions=unname(counts[["transitions"]]),
    fits=unname(counts[["fits"]]),auxiliary_realizations=unname(counts[["shared"]]),
    retries=if(static)0L else 1L,scientific_replays=0L,deterministic_units=if(order_control)4L else 0L,
    retained_rc2=24L,retained_rc3=3L)
write.table(accounting,file.path(out,"computation.tsv"),sep="\t",quote=FALSE,row.names=FALSE)
for(g in names(q))cat(sprintf("RC4 %s %s PASS; %d focused assertions\n",g,if(static)"PREFLIGHT"else"NATIVE",q[[g]]))
print(accounting,row.names=FALSE)
