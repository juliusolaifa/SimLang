args<-commandArgs(TRUE)
stopifnot(length(args)==4L)
root<-normalizePath(args[[1L]])
out<-normalizePath(args[[2L]])
library(SimLang,lib.loc=normalizePath(args[[3L]]))
prior<-normalizePath(args[[4L]])
ns<-asNamespace("SimLang")
f<-function(n)get(n,envir=ns,inherits=FALSE)
hash<-f("sl_w1e4_hash")
sha<-function(p)digest::digest(file=p,algo="sha256",serialize=FALSE)
counter<-new.env(parent=emptyenv())
counter$blocked<-0L
groups<-new.env(parent=emptyenv())
need<-function(g,ok,label){
    n<-if(is.null(groups[[g]]))1L else groups[[g]]+1L
    if(!isTRUE(ok))stop(sprintf("A6-R1 %s assertion %d failed: %s",g,n,label),call.=FALSE)
    groups[[g]]<-n
}
eq<-function(g,x,y,label)need(g,identical(x,y),label)
refuse<-function(g,expr,code,label){
    r<-tryCatch(force(expr),error=identity)
    need(g,inherits(r,"error")&&identical(r[["code"]],code),paste(label,"actual",r[["code"]]))
    cat(g,"refused",code,label,"\n")
}
tsv<-function(x,n)write.table(x,file.path(out,n),sep="\t",row.names=FALSE,quote=FALSE)
bytes<-function(p)readBin(p,"raw",n=file.info(p)$size)
save<-function(x,n)saveRDS(x,file.path(out,n),version=2)
unique_names<-function(x)!is.list(x)||(!anyDuplicated(names(x))&&all(vapply(x,unique_names,logical(1))))
for(n in c("sl_rc2_unit_local","sl_5b_step","sl_m1_realize_method_local","sl_rc1_shared_realize_local",
           "sl_rc2_sampler_run_local","sl_regression_host_local","sl_w3d3_fit_local")){
    if(!exists(n,ns,inherits=FALSE))next
    guard<-substitute({
        counter$blocked<-counter$blocked+1L
        stop(paste("forbidden new scientific computation",name),call.=FALSE)
    },list(name=n))
    suppressMessages(trace(n,tracer=guard,where=ns,print=FALSE))
}

run<-function(){
    on.exit({
        k<-ls(groups)
        tsv(data.frame(group=k,assertions=vapply(k,function(n)groups[[n]],integer(1))),"assertions.tsv")
        tsv(data.frame(scientific_units=0L,scientific_attempts=0L,rng_transitions=0L,fit_calls=0L,
            optimizer_calls=0L,scientific_replays=0L,new_shared=0L,new_methods=0L,forbidden_calls=counter$blocked),
            "accounting.tsv")
    })
    g<-"baseline"
    source_dir<-file.path(root,"qualification/a6")
    src<-lapply(file.path(source_dir,paste0("A6-stage-",1:3,".siml")),sl_read)
    resources<-as.list(read.delim(file.path(source_dir,"RESOURCES.tsv"))[1L,])
    nreps<-c(4L,8L,16L)
    directory<-file.path(out,"custody")
    stopifnot(dir.create(directory))
    ledger<-file.path(directory,paste0("ledger-",1:3))
    seals<-file.path(directory,paste0("seal-",1:3))
    stage<-paste0("a6-stage-",1:3)
    store<-file.path("results",stage)
    bind<-lapply(1:3,function(i)list(source=src[[i]],namespace="a6-compatible-extension",revision="r1",
        store=store[[i]],snapshot=stage[[i]],resources=resources))
    lifecycle<-function(d)f("sl_rc1_public_lifecycle_local")(d[["source"]],NULL,NULL,d[["namespace"]],
        d[["revision"]],d[["store"]],d[["snapshot"]],NULL,NULL,"common_probability",d[["resources"]])
    life<-lapply(bind,lifecycle)
    plans<-lapply(life,function(l)l[["context"]][["plan"]])
    pubs<-lapply(bind,function(d)list(source=d[["source"]],execute_source=NULL,report_source=NULL,
        namespace=d[["namespace"]],revision=d[["revision"]],capability="common_probability",store=d[["store"]],
        snapshot_label=d[["snapshot"]],resources=d[["resources"]]))
    public<-function(i,fun,...)do.call(fun,c(pubs[[i]],list(...)))
    extend<-function(i,j,slots=integer(),a=NULL,from=seals[[i]],to=seals[[j]],
                      destination=src[[j]],origin_resources=resources,destination_resources=resources){
        sl_extend(src[[i]],destination,NULL,NULL,"a6-compatible-extension","r1","r1",store[[i]],store[[j]],
            stage[[j]],"extend_and_seal",destination_slots=slots,origin_snapshot_label=stage[[i]],
            origin_path=from,origin_checkpoint_anchor=a,capability="common_probability",path=ledger[[j]],
            origin_resources=origin_resources,resources=destination_resources,extension_seal_store=to)
    }
    eq(g,as.character(packageVersion("SimLang")),"0.0.0.9214","exact candidate version")
    eq(g,sum(read.delim(file.path(prior,"assertions.tsv"))[["passed"]]),558L,"carried diagnostic assertion register")
    h<-vapply(src,function(x)digest::digest(x,algo="sha256",serialize=FALSE),character(1))
    prior_ids<-read.delim(file.path(prior,"stage-identities.tsv"))
    eq(g,h,prior_ids[["source_sha256"]],"exact frozen source bytes")
    eq(g,vapply(plans,function(p)p[["identity"]][["declared_units"]],integer(1)),nreps,"frozen cohort sizes")
    allocation<-read.delim(file.path(prior,"allocation-prefix.tsv"))
    old_plans<-readRDS(file.path(prior,"prospective-plans.rds"))
    assignments<-list()
    for(i in 1:3)for(slot in seq_len(nreps[[i]])-1L){
        r<-allocation[allocation[["stage"]]==i&allocation[["slot"]]==slot,]
        task<-f("sl_rc2_task_local")(plans[[i]],slot)
        old<-old_plans[[i]][["identity"]];new<-plans[[i]][["identity"]]
        original<-old[["allocation"]][["records"]][[slot+1L]]
        current<-task[["streams"]][["X"]][["record"]]
        eq(g,hash(task[["unit"]]),r[["unit"]],"prior scientific unit identity")
        eq(g,hash(original),r[["allocation"]],"original build-specific allocation record")
        eq(g,old[["config"]],new[["config"]],"immutable seed and reserved stream capacity")
        expected<-original
        expected[["request"]][["contract"]]<-sub(old[["software_manifest_sha256"]],new[["software_manifest_sha256"]],
            original[["request"]][["contract"]],fixed=TRUE)
        eq(g,current,expected,"only software identity changed in the allocation contract")
        start<-f("sl_5b_at")(new[["config"]],current,0L)[["state"]]
        eq(g,start,f("sl_5b_at")(old[["config"]],original,0L)[["state"]],"identical stream start without sampling")
        assignments[[length(assignments)+1L]]<-data.frame(stage=i,slot=slot,stable_unit=r[["unit"]],
            old_contract=hash(original),new_contract=hash(current),initial_state_sha256=hash(start))
    }
    tsv(do.call(rbind,assignments),"allocation-parity.tsv")
    tsv(data.frame(stage=1:3,source_sha256=h,plan_id=vapply(plans,`[[`,character(1),"plan_id")),"stage-identities.tsv")
    cat("A6-R1 retained source and allocation gates passed.\n")

    g<-"supplied"
    supplied<-readRDS(file.path(prior,"supplied-reducer-probes.rds"))
    summaries<-read.delim(file.path(prior,"supplied-combined-cohort.tsv"))
    eq(g,supplied[["scope"]],"supplied_only_no_stochastic_or_sealed_receipt","exact separate supplied scope")
    fixtures<-supplied[["fixtures"]]
    original_hashes<-vapply(fixtures,`[[`,character(1),"sha256")
    base_state<-function(i)f("sl_c5_event_base")(life[[i]][["header"]])
    supplied_slice<-function(i,indices){
        state<-base_state(i)
        state[["status"]][indices]<-"Recorded"
        state[["attempts"]][indices]<-1L
        state[["terminal"]][indices]<-fixtures[indices]
        state
    }
    state<-supplied_slice(1,1:4)
    for(i in 2:3){
        proof<-f("sl_rc4_sealed_compatibility_local")(life[[i-1L]],life[[i]])
        append<-supplied_slice(i,seq.int(nreps[[i-1L]]+1L,nreps[[i]]))
        previous<-state
        z<-f("sl_rc4_project_local")(life[[i-1L]],life[[i]],state,append,list(scope="supplied_only"),proof)
        state<-z[["state"]];p<-z[["value"]]
        n<-nreps[[i]]
        eq(g,state[["terminal"]],head(fixtures,n),"exact combined receipt bytes from supplied operands")
        eq(g,head(state[["terminal"]],nreps[[i-1L]]),previous[["terminal"]],"no inherited receipt rewrite")
        units<-p[["custody"]][["units"]]
        eq(g,vapply(units,`[[`,character(1),"version"),head(original_hashes,n),"original supplied versions")
        eq(g,vapply(units,`[[`,character(1),"issuing_plan"),
            vapply(head(fixtures,n),function(r)r[["record"]][["plan_id"]],character(1)),"original supplied issuing plans")
        eq(g,vapply(units,`[[`,character(1),"schema"),rep("A6-supplied-projection-probe",n),"no synthetic receipt admitted as science")
        eq(g,vapply(units,`[[`,character(1),"part"),
            c(rep("inherited",nreps[[i-1L]]),rep("appended",n-nreps[[i-1L]])),"inherited and appended map")
        cells<-p[["report"]][["rows"]][[1L]][["cells"]]
        comparisons<-summaries[summaries[["stage"]]==i,]
        for(j in seq_len(nrow(comparisons))){
            key<-comparisons[["evaluation"]][[j]]
            v<-cells[[key]]
            need(g,abs(v[["value"]]-comparisons[["base_r_point"]][[j]])<5e-13,"independent combined cohort point")
            eq(g,v[["denominator"]],n,"complete pooled denominator")
            eq(g,cells[[paste0(key,"MCSE")]][["status"]],"Withheld","supplied objects cannot establish admitted MCSE")
        }
        save(p,paste0("stage-",i,"-supplied-projection.rds"))
    }
    bad<-state
    bad[["terminal"]][[16L]]<-bad[["terminal"]][[15L]]
    refuse(g,f("sl_rc4_extension_units_local")(plans[[3L]],bad,1:8),"RC4_EXTENSION_COHORT","duplicate unit receipt")
    bad<-state
    bad[["terminal"]][16L]<-list(NULL)
    refuse(g,f("sl_rc4_extension_units_local")(plans[[3L]],bad,1:8),"RC4_EXTENSION_COHORT","missing unit receipt")
    bad<-state
    bad[["terminal"]][[16L]][["record"]][["schema"]]<-"corrupt"
    refuse(g,f("sl_rc4_extension_units_local")(plans[[3L]],bad,1:8),"RC4_EXTENSION_COHORT","changed receipt version")
    cat("A6-R1 supplied combined cohort gates passed.\n")

    g<-"custody"
    for(i in 1:3){
        stopifnot(dir.create(seals[[i]]))
        eq(g,public(i,sl_execute,path=ledger[[i]],action="start")[["recorded"]],0L,"empty authenticated ledger")
    }
    a1<-public(1,sl_snapshot,seal_store=seals[[1L]],action="seal",path=ledger[[1L]])
    at<-list(a1)
    seal_file<-function(i)file.path(seals[[i]],paste0(stage[[i]],".rds"))
    for(i in 2:3){
        predecessor<-list(binding=bind[[i-1L]],anchor=at[[i-1L]],bytes=bytes(seal_file(i-1L)))
        verified<-f("sl_rc4_extension_chain_local")(life[[i-1L]],readRDS(seal_file(i-1L)))
        events<-f("sl_c5_seal_event_bytes_local")(ledger[[i]],base_state(i))
        # The production encoder is exercised with real empty prefixes. Public
        # extension must refuse these incomplete snapshots as dispatch origins.
        pub<-f("sl_rc4_extension_publish_local")(life[[i-1L]],life[[i]],predecessor,verified[["state"]],events,seals[[i]])
        at[[i]]<-pub[["anchor"]]
        r<-public(i,sl_snapshot,seal_store=seals[[i]],anchor=at[[i]],action="restore_extension")
        eq(g,r,pub[["report"]],"actual composed seal restoration")
        need(g,unique_names(r)&&sum(r[["rows"]][[1L]][["status_counts"]][["Recorded"]])==0L,
            "complete empty roster with unique report fields")
        need(g,all(vapply(r[["rows"]][[1L]][["cells"]],function(x)identical(x[["status"]],"Withheld"),logical(1))),
            "empty receipts withhold scientific results")
        eq(g,length(pub[["custody"]][["units"]]),nreps[[i]],"registered unit inventory")
        for(mode in c("anchored","live")){
            file<-file.path(out,paste0("stage-",i,"-",mode,".rds"))
            path<-if(mode=="live")ledger[[i]]else NULL
            custody<-list(seal_store=seals[[i]],snapshot_anchor=at[[i]],path=path,extension=TRUE)
            export<-function(action,anchor=NULL)do.call(sl_export_report,c(pubs[[i]],custody,
                list(action=action,export_path=file,anchor=anchor)))
            anchor<-export("publish")
            eq(g,anchor[["snapshot_id"]],r[["snapshot_id"]],"combined projection export identity")
            eq(g,sha(file),anchor[["sha256"]],"combined export byte custody")
            need(g,isTRUE(export("verify",anchor)[["verified"]]),"public extension export verified")
            q<-readRDS(file)
            eq(g,q[["report"]][["rows"]],r[["rows"]],"export report reconstructed from custody")
            need(g,unique_names(q),"export unique fields")
        }
    }
    save(at,"diagnostic-seal-anchors.rds")
    cat("A6-R1 public composed custody gates passed on empty same-build prefixes.\n")

    g<-"controls"
    new_store<-file.path(directory,"new")
    stopifnot(dir.create(new_store))
    refuse(g,extend(1,2,4:7,at[[1L]],to=new_store),"RC4_EXTENSION_INCOMPLETE","empty ordinary predecessor")
    refuse(g,extend(2,3,8:15,at[[2L]],to=new_store),"RC4_EXTENSION_INCOMPLETE","empty composed predecessor")
    refuse(g,extend(2,3,0L,at[[2L]],to=new_store),"RC4_EXTENSION_SLOTS","original-slot dispatch")
    changed<-function(from,to)charToRaw(enc2utf8(sub(from,to,enc2utf8(rawToChar(src[[3L]])),fixed=TRUE)))
    refuse(g,extend(2,3,8:15,at[[2L]],to=new_store,destination=changed("0.8 * statistic","0.9 * statistic")),
        "RC4_EXTENSION_COMPATIBILITY","incompatible method")
    refuse(g,extend(2,3,8:15,at[[2L]],to=new_store,destination=changed("sigma2 : ℝ₊ = [1]","sigma2 : ℝ₊ = [2]")),
        "RC4_EXTENSION_COMPATIBILITY","incompatible generating law")
    refuse(g,extend(2,3,8:15,at[[2L]],to=new_store,destination=changed("20260606","20260607")),
        "RC4_EXTENSION_COMPATIBILITY","different seed and assigned streams")
    small<-resources;small[["reserve_units"]]<-8
    refuse(g,extend(2,3,8:15,at[[2L]],to=new_store,origin_resources=small,destination_resources=small),
        "RC2_RESOURCE_RESERVATION","insufficient reservation")
    prior_a<-readRDS(file.path(prior,"single-hop-empty-projection.rds"))[["custody"]][["origin_anchor"]]
    refuse(g,extend(1,2,4:7,prior_a,from=file.path(prior,"custody-probes/seal-1"),to=new_store),
        "SEAL_HEADER","wrong-build ordinary origin")
    good<-readRDS(seal_file(3))
    restore_modified<-function(name,modified,anchor=at[[3L]]){
        dir<-file.path(directory,name)
        stopifnot(dir.create(dir))
        path<-file.path(dir,basename(seal_file(3)))
        saveRDS(modified,path,version=3,compress=FALSE)
        if(missing(anchor))anchor[["sha256"]]<-sha(path)
        public(3,sl_snapshot,seal_store=dir,anchor=anchor,action="restore_extension")
    }
    bad<-good;bad[["custody"]][["units"]][[16L]]<-bad[["custody"]][["units"]][[15L]]
    refuse(g,restore_modified("duplicate",bad),"RC4_EXTENSION_CUSTODY","duplicate sealed mapping")
    refuse(g,restore_modified("stale",bad,at[[3L]]),"SEAL_DIGEST","stale top anchor")
    bad<-good;bad[["custody"]][["units"]][16L]<-NULL
    refuse(g,restore_modified("missing",bad),"RC4_EXTENSION_CUSTODY","missing sealed mapping")
    bad<-good;bad[["origin"]][["bytes"]][[1L]]<-as.raw(0)
    refuse(g,restore_modified("predecessor",bad),"SEAL_DIGEST","damaged predecessor bytes with updated outer anchor")
    bad<-good;bad[["events"]][[1L]]<-bytes(file.path(ledger[[2L]],"header.rds"))
    refuse(g,restore_modified("append",bad),"SEAL_HEADER","wrong append event header")
    bad<-good;bad[["origin"]]<-list(binding=bind[[3L]],anchor=at[[3L]],bytes=bytes(seal_file(3)))
    refuse(g,restore_modified("cycle",bad),"RC4_EXTENSION_LINEAGE","self-predecessor plan")
    bad<-good;bad[["identity"]][["software_manifest_sha256"]]<-strrep("0",64L)
    refuse(g,restore_modified("wrong-build",bad),"RC4_EXTENSION_BUILD","wrong build inside composed seal")
    file<-file.path(out,"stage-3-live.rds")
    exported<-readRDS(file)[["report"]]
    refuse(g,public(3,sl_export_report,export_path=file,action="verify",path=ledger[[2L]],
        seal_store=seals[[3L]],snapshot_anchor=at[[3L]],extension=TRUE,
        anchor=list(sha256=sha(file),report_id=exported[["report_id"]],snapshot_id=at[[3L]][["snapshot_id"]])),
        "RC4_EXTENSION_LIVE","live append path differs from seal")
    need(g,all(vapply(ledger,function(p)identical(list.files(p),"header.rds"),logical(1))),"zero actual attempts")
    eq(g,counter$blocked,0L,"no science boundary invoked")
    cat("A6-R1 NONDISPATCH QUALIFICATION PASS. Populated custody remains on hold.\n")
}
run()
