source(file.path(commandArgs(TRUE)[[1L]],"qualification/a1-r1/helpers.R"))
source <- a1_original()
check(identical(f("sl_m1_source_hash")(source),"97af1f8428e79d7af5600f599041692c89fe49df72af61e484ccc97e62b57751"))
r <- policy(18,180,obs=8400,primitives=16800,methods=540,shared=180,per_unit=100)
a <- time_it("A1 public validation and exact registration",valid(source,r))
h <- a$identity
work <- h$resources$declared_work
check(!a$dispatch_authorized&&!a$registered_state_realized&&h$declared_units==180L&&
    h$declared_streams==180L&&length(h$scenario_order)==18L&&h$replication$replicates==10L)
check(identical(unlist(work),c(observations=8400,elements=8400,primitives=16800,methods=540,shared=180,fits=0)))
check(h$resources$roster$max_events==360&&h$config$capacity==180L&&length(h$evaluations)==24L)
tokens<-f("sl_5a_check")(h$allocation)
check(length(tokens)==180L&&!anyDuplicated(tokens)&&
    identical(vapply(h$allocation$records,function(x)x$slot,integer(1)),0:179))
units<-lapply(0:179,function(i)f("sl_rc2_unit_key_local")(a,i))
check(!anyDuplicated(units)&&all(vapply(split(units,rep(1:18,each=10)),function(x)
    identical(vapply(x,function(u)u$replicate,integer(1)),1:10),logical(1))))
saveRDS(a,file.path(out,"original-A1-prospective-plan.rds"))
write_evidence(data.frame(field=names(work),planned=unname(unlist(work)),performed=0L),"original-A1-work.tsv")
refused(source,NULL,"RC2_ROSTER")
s <- fixture()
p <- policy(5,25)
base <- valid(s,p)
for(n in c("max_scenarios","max_units","max_streams","max_observations","max_elements","max_methods","max_shared")){
    bad<-p;bad[[n]]<-bad[[n]]-1
    refused(s,bad,switch(n,max_scenarios="DESIGN_RESOURCE",max_units="RC2_RESOURCE_ROSTER",
        max_streams="RC2_RESOURCE_ROSTER","RC2_RESOURCE_WORK"))
}
s2 <- replace_source(s,"PointMass(location) : 1","Normal(location, 1) : 2")
r2 <- policy(5,25,obs=50,primitives=100,per_unit=2)
check(valid(s2,r2)$identity$resources$declared_work$primitives==100)
for(n in c("max_primitives","max_elements_per_unit")){
    bad<-r2;bad[[n]]<-bad[[n]]-1
    refused(s2,bad,"RC2_RESOURCE_WORK")
}
for(x in list(1.5,Inf,2^53,NA_real_,TRUE,structure(2L,names="ambiguous"))){
    bad<-p;bad$max_units<-x
    refused(s,bad,"RC2_RESOURCE_CONTRACT")
}
bad<-p;bad$extra<-3L
refused(s,bad,"RC2_RESOURCE_CONTRACT")
bad<-p;bad$max_attempts<-9
refused(s,bad,"RC2_RESOURCE_CONTRACT")
bad<-p;bad$reserve_units<-26
refused(s,bad,"RC2_RESOURCE_RESERVATION")
one<-fixture("1",5L)
bad<-policy(1,5,reserve=7)
refused(one,bad,"RC2_RESOURCE_ROSTER")
bad<-policy(1,5,reserve=4)
refused(one,bad,"RC2_RESOURCE_RESERVATION")
limits <- f("sl_rc2_resources_local")(policy(256,1000000,1000000,attempts=8))
derive <- f("sl_rc2_resource_roster_local")
r0 <- list(policy="fixed",scope="per_scenario",replicates=62499L)
check(derive(limits,"s",r0,1L,FALSE)$max_events==999984)
refuse(derive(limits,"s",replace(r0,3L,list(62500L)),1L,FALSE),"RC2_RESOURCE_EVENTS")
refuse(derive(limits,paste0("s",1:256),replace(r0,3L,list(1000000L)),16L,FALSE),"RC2_RESOURCE_ROSTER")
refuse(derive(limits,"s",replace(r0,1L,list("adaptive")),1L,FALSE),"RC2_ROSTER")
badfit <- sl_read(file.path(root,"qualification/rc2/binary.siml"))
refused(badfit,policy(1,2,streams=4,obs=128,primitives=128,per_unit=64,methods=2,shared=0),
    "RC2_RESOURCE_WORK")
refused(replace_source(s,"v = Shared.avg, T = targets.T","v = context.location, T = targets.T"),p,
    "TEMPLATE_SOURCE_PRIVATE")
bound<-do.call(sl_bind_requests,c(public(s),list(resources=p)))
check(bound$status=="RequestsBound"&&!bound$filesystem_action&&!bound$request$dispatch_authorized&&
    identical(bound$request$plan_id,base$plan_id))
passes("resources")
