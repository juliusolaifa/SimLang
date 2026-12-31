# Read the authenticated native RC2 fixture artifact. Do not dispatch a
# generator, adapter, audit, or additional logical unit.
artifact<-normalizePath(Sys.getenv("RC2_PRIOR_NATIVE_ARTIFACT"),mustWork=TRUE)
files<-list.files(artifact,"^computation[.]tsv$",recursive=TRUE,full.names=TRUE)
stopifnot(length(files)==1L)
recorded<-read.delim(files[[1L]],check.names=FALSE)
root<-dirname(files[[1L]])
identity<-readLines(file.path(dirname(root),"source-identity.txt"))
stopifnot("commit=c0243c27dbfb43f01a60b0505b90a797f210c6e9"%in%identity)
fixture_names<-c("normal","bernoulli","pointmass","student","mvnormal","binomial","poisson",
    "uniform","exponential","conditional","binary","count")
stopifnot(identical(recorded$fixture,fixture_names))
records<-lapply(fixture_names,function(name){
    path<-file.path(root,paste0("ledger-",name))
    events<-lapply(list.files(path,"^e-[0-9]+[.]rds$",full.names=TRUE),function(f)readRDS(f)$record)
    kind<-vapply(events,`[[`,character(1),"kind")
    stopifnot(identical(kind,rep(c("begin","finish"),2L)))
    stopifnot(identical(vapply(events,`[[`,integer(1),"attempt"),rep.int(1L,4L)))
    units<-lapply(events[kind=="finish"],function(e)e$detail$record)
    stopifnot(length(units)==2L,all(vapply(units,function(u)
        identical(u$schema,"SimLang-RC2-unit-v1")&&identical(u$status,"Recorded"),logical(1))))
    samples<-unlist(lapply(units,function(u)lapply(u$observation$record$records,`[[`,"sample")),
        recursive=FALSE,use.names=FALSE)
    samples<-Filter(Negate(is.null),samples)
    stopifnot(all(vapply(samples,function(s)length(s$numerators)==s$primitive_steps&&s$cursor$used-s$start$used==s$primitive_steps,logical(1))))
    adapters<-sum(vapply(units,function(u)sum(vapply(u$methods,function(m)
        length(m$adapter_fits),integer(1))),integer(1)))
    steps<-sum(vapply(samples,`[[`,integer(1),"primitive_steps"))
    data.frame(fixture=name,logical_units=length(units),generator_calls=length(samples),
        primitive_calls=steps,independent_reference_primitives=steps,adapter_calls=adapters,
        transform_replays=sum(vapply(samples,`[[`,integer(1),"count")),explicit_unit_replays=0L,retries=0L)
})
verified<-do.call(rbind,records)
metrics<-setdiff(names(verified),c("primitive_calls","independent_reference_primitives","fixture"))
for(n in metrics)stopifnot(identical(as.double(recorded[[n]]),as.double(verified[[n]])))
intact<-verified$fixture!="binary"
stopifnot(identical(as.double(recorded$primitive_calls[intact]),as.double(verified$primitive_calls[intact])))
stopifnot(identical(as.double(recorded$independent_reference_primitives[intact]),
    as.double(verified$independent_reference_primitives[intact])))
stopifnot(verified$primitive_calls[!intact]!=recorded$primitive_calls[!intact],
    sum(verified$logical_units)==24L,sum(verified$generator_calls)==32L,sum(verified$adapter_calls)==4L)
dir.create("rc2-evidence",showWarnings=FALSE)
write.table(verified,file.path("rc2-evidence","corrected-computation.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
write.table(recorded,file.path("rc2-evidence","first-run-computation.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
cat(sprintf("RC2 RETAINED ACCOUNTING PASS; twelve fixture ledgers, %d primitive transitions, zero new stochastic units\n",
    sum(verified$primitive_calls)))
