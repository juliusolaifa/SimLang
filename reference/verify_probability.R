args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
fn<-function(x)get(x,asNamespace("SimLang"));p<-fn("sl_installed_profile")()
read<-function(n)read.delim(file.path(root,n),colClasses="character",check.names=FALSE,quote="",comment.char="",na.strings=NULL,fileEncoding="UTF-8")
laws<-read("law-register.tsv");bind<-read("probability-register.tsv");ctl<-read("probability-controls.tsv")
k<-0L;check<-function(ok,label){if(!isTRUE(ok))stop(sprintf("Probability reference assertion %d: %s",k+1L,label),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
prior<-seed();kind<-RNGkind()
e<-function(x)fn("sl_d4_evaluate")(enc2utf8(x),p)
decode<-fn("sl_a4_unhex")
value<-function(z)decode(z$outcome$payload$items[[1L]]$bits)
keys<-function(c)vapply(c,function(x)paste(x$signature$form,x$signature$id,sep=":"),character(1),USE.NAMES=FALSE)
check(nrow(laws)==11L&&setequal(laws$law,fn("sl_d4_laws")),"complete law inventory")
check(setequal(laws$law[laws$sampling=="scalar"],names(fn("sl_5c_algorithms"))),"sampler inventory")
check(setequal(setdiff(keys(fn("sl_d4_catalog")()),keys(fn("sl_c4_catalog")())),c(paste("call",laws$law,sep=":"),paste(bind$form,bind$id,sep=":"))),"complete additional descriptor/binder catalog")
for(i in seq_len(nrow(laws))){
    z<-e(laws$expression[i]);q<-z$outcome$payload
    check(z$status=="Available",paste(laws$law[i],"descriptor",z$status))
    check(identical(z$outcome$type$law,laws$law[i])&&identical(q$kind,"law_descriptor")&&!q$sampling_authorized&&z$exact_on_inputs,"descriptor identity/evidence")
    check(setequal(names(q$parameters),strsplit(laws$parameters[i],", ",fixed=TRUE)[[1]]),"parameter identity")
    cat("LAW REFERENCE CASE:",laws$law[i],z$status,"\n")
}
for(i in seq_len(nrow(bind))){
    z<-e(bind$expression[i]);check(z$status=="Available",paste(bind$id[i],z$status))
    if(bind$kind[i]=="sequence")check(identical(as.integer(unlist(z$outcome$payload$values)),as.integer(strsplit(bind$values[i],",",fixed=TRUE)[[1]])),"indices")
    else check(abs(value(z)-as.numeric(bind$values[i]))<2e-15,"binder reference")
    check(!z$dispatch_authorized&&z$scientific_admission=="not_established","no dispatch")
}
for(i in seq_len(nrow(ctl))){
    z<-e(ctl$expression[i]);check(z$status==ctl$status[i],paste(ctl$id[i],z$status,ctl$status[i]))
    if(z$status=="Available")check(abs(value(z)-as.numeric(ctl$value[i]))<2e-15,"control value")
    cat("PROBABILITY CONTROL:",ctl$id[i],z$status,"\n")
}
# Independent R stream reference for six separately allocated slots.
sources<-c("Normal(2, 4)","Bernoulli(0.25)","Bernoulli(0)","Bernoulli(1)","PointMass(3)","Normal(0, 1)")
steps<-c(2L,1L,0L,0L,0L,2L);n<-4L
ref<-function(){
    old<-seed();rk<-RNGkind();on.exit({do.call(RNGkind,as.list(rk));if(is.null(old)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",old,.GlobalEnv)},add=TRUE)
    RNGkind("L'Ecuyer-CMRG");set.seed(2026L);s<-seed()
    lapply(seq_along(sources),function(i){
        assign(".Random.seed",s,.GlobalEnv);u<-runif(n*steps[i]);s<<-parallel::nextRNGStream(s)
        if(i %in% c(1L,6L)){z<-sqrt(-2*log(u[seq(1,2*n,2)]))*cos(2*pi*u[seq(2,2*n,2)]);if(i==1L)2+2*z else z}
        else if(i==2L)as.double(u<0.25)else rep(c(0,1,3)[i-2L],n)
    })
}
expected<-ref()
sess<-fn("sl_e4_start")(profile=p)
plans<-lapply(sources,function(x)fn("sl_5c_plan")(sess,x,p))
addresses<-lapply(seq_along(sources),function(i)fn("sl_5a_address")("ref4","scenario",as.integer(i),"data","draw"))
requests<-lapply(seq_along(sources),function(i)fn("sl_5a_request")(addresses[[i]],plans[[i]]$contract,as.integer(max(1,n*steps[i]))))
base<-fn("sl_5a_start")(fn("sl_5a_config")("ref4",2026L,10L))
reg<-fn("sl_5a_register")(base,requests)$registry
check(fn("sl_5a_extension")(base,reg),"append only registry")
check(identical(fn("sl_5a_register")(reg,requests)$registry,reg),"registration replay")
for(i in seq_along(sources)){
    plan<-plans[[i]];check(identical(plan$steps_per_sample,steps[i]),"plan consumption")
    cur<-fn("sl_5b_open")(reg,addresses[[i]],plan$contract)
    z<-fn("sl_5c_sample")(reg,cur,plan,n,p)
    check(z$status=="Available"&&z$primitive_steps==n*steps[i]&&z$cursor$used==n*steps[i],"batch and budget")
    got<-vapply(z$payload$items,function(a)decode(a$bits),numeric(1),USE.NAMES=FALSE)
    check(isTRUE(all.equal(got,expected[[i]],tolerance=2e-14,check.attributes=FALSE)),"independent stream reference")
    check(identical(z,fn("sl_5c_replay")(reg,plan,z,p)),"exact local replay")
    cat("SAMPLER REFERENCE CASE:",sources[i],z$status,"\n")
}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
check(err(fn("sl_5c_plan")(sess,"Poisson(2)",p)),"unsupported sampler refused")
check(err(fn("sl_5a_lookup")(base,addresses[[1]])),"lookup cannot allocate")
bad<-requests[[1]];bad$budget<-bad$budget+1L
check(err(fn("sl_5a_register")(reg,list(bad))),"changed budget refused")
check(identical(prior,seed())&&identical(kind,RNGkind()),"ambient RNG unchanged")
cat(sprintf("STL-R4 SCOPED NATIVE PROBABILITY REFERENCE PASS; %d assertions; 11 descriptors; 4 additional forms; 10 controls; 6 sampler batches; no general dispatch\n",k))
