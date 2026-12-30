# Preserve the full original qualification gate. On unexpected error,
# report the live call stack and integer-validator operands before unwinding.
withCallingHandlers({
args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E5D-R2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output μ̂ : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-paste(c("    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)","    method Second = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"),collapse="\n")
src<-paste(sub(method0,method1,txt,fixed=TRUE),
 "method MeanTemplate {\n input n : ℕ₊\n input X : ℝ(n)\n target T : ℝ\n a = mean(X)\n output μ̂ : Estimate(T) = a\n output C : ConfidenceSet(T) = interval(a-1,a+1)\n}",sep="\n")
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
scope<-path("e5b","study","CustomMetric")
sk<-key("study",path("e5b","module","CustomMetric"),"r1")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
mk<-child("method","Mean");bk<-child("method","Second");tk<-child("target",path("name","center"))
def<-key("method",path("e5b","module","MeanTemplate"),"r1")
port<-function(m,o)list(producer=m,output=o)
entry<-function(m,o)list(port=port(m,o),target=tk,definition=def,basis="declared_comparison")
ce<-function(m,level)list(port=port(m,"C"),target=tk,level=level,representation="closed_interval",basis="nominal_fixture")
entries<-list(entry(mk,"μ̂"),entry(mk,"C"),entry(bk,"μ̂"),entry(bk,"C"))
ces<-list(ce(mk,"0.95"),ce(bk,"0.90"))
md<-function(s=src,es=entries)list(schema="SimLang-C7-estimator-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=es)
cm<-function(s=src,es=ces)list(schema="SimLang-W1D1-metadata-v0.1",source_sha256=digest::digest(raw(s),algo="sha256",serialize=FALSE),study=sk,entries=es)
run<-function(s=src,m=md(s),c=cm(s),rev="r1",o=list(),kn=list())fn("sl_c7_estimator_contracts_local")(raw(s),profile,"e5b",rev,"CustomMetric",m,o,kn,confidence_metadata=c)

stage<-"baseline contract"
cat("E5D-R2 stage:",stage,"\n")
z<-run();reg<-z$registry;ids<-names(z$scenarios)
rows<-z$information$ordinary$dependency$elaboration$ports$inputs$design$assignments
n0<-as.integer(as.numeric(rows[[ids[1L]]]$n$literal))
args0<-function(s=src,scenario=ids[1L],replicate=1L,method=mk,output="C",obs=list(X=rep(0,n0)),use="covers",m=md(s),confidence=cm(s),revision="r1")
 list(source=raw(s),profile=profile,namespace="e5b",revision=revision,study="CustomMetric",
      metadata=m,confidence_metadata=confidence,scenario=scenario,replicate=replicate,
      method=method,output=output,observations=obs,use=use)
fixture<-function(...)do.call(fn("sl_c7_interval_fixture_local"),args0(...))
# Put the receipt after dots so only an exact named receipt can bind.
verify<-function(...,receipt)do.call(fn("sl_c7_interval_fixture_check_local"),
    c(list(candidate=receipt),args0(...)))
# Preflight argument identity, without calling the scientific executor.
probe<-args0(confidence=cm(),replicate=1L)
check(identical(names(probe),setdiff(names(formals(fn("sl_c7_interval_fixture_local"))),"max_rows")))
check(identical(probe$replicate,1L)&&identical(probe$confidence_metadata,cm()))
check(identical(names(formals(verify)),c("...","receipt")))

# Two distinct templates, same target, different estimator formula and
# nominal level. Both independently replay their own observed inputs.
s<-sub("method Second = MeanTemplate(","method Second = ShiftTemplate(",src,fixed=TRUE)
s<-paste(s,"method ShiftTemplate {\n input n : ℕ₊\n input X : ℝ(n)\n target T : ℝ\n a = mean(X)+1\n output μ̂ : Estimate(T) = a\n output C : ConfidenceSet(T) = interval(a-2,a+2)\n}",sep="\n")
def2<-key("method",path("e5b","module","ShiftTemplate"),"r1")
es<-entries;es[[3L]]$definition<-def2;es[[4L]]$definition<-def2
m2<-md(s,es);c2<-cm(s)
stage<-"two-definition contract"
cat("E5D-R2 stage:",stage,"\n")
q<-run(s,m2,c2);keys<-c(token(mk),token(bk))
check(length(q$inventory)==2L&&length(q$scenarios)==6L)
check(!q$runnable&&!q$scientific_admission&&!q$dispatch_authorized)
check(identical(q$inventory[[keys[1L]]]$identity$definition,def)&&
      identical(q$inventory[[keys[2L]]]$identity$definition,def2))
check(q$inventory[[keys[1L]]]$procedure_id!=q$inventory[[keys[2L]]]$procedure_id)
decode<-fn("sl_a4_unhex");rows<-q$information$ordinary$dependency$elaboration$ports$inputs$design$assignments
for(sid in names(q$scenarios)){
    n<-as.integer(as.numeric(rows[[sid]]$n$literal));theta<-as.numeric(rows[[sid]][["μ"]]$literal)
    # Balanced integer observations have exact binary64 mean for even n.
    x<-rep(c(theta-2,theta+2),length.out=n);obs<-list(X=x)
    stage<-"first method"
    cat("E5D-R2 stage:",stage,"; scenario:",sid,"; n:",n,"; theta:",theta,"\n")
    a<-fixture(s=s,scenario=sid,obs=obs,m=m2,confidence=c2)
    stage<-"second method"
    cat("E5D-R2 stage:",stage,"\n")
    b<-fixture(s=s,scenario=sid,method=bk,obs=obs,m=m2,confidence=c2)
    stage<-"identity and numerical checks"
    cat("E5D-R2 dispositions:",a$status,b$status,"\n")
    check(a$status=="FixtureAdmitted"&&b$status=="FixtureAdmitted")
    check(identical(a$receipt$role$identity,b$receipt$role$identity)&&
          !identical(a$receipt$port,b$receipt$port))
    check(identical(a$procedure_id,q$inventory[[keys[1L]]]$procedure_id)&&
          identical(b$procedure_id,q$inventory[[keys[2L]]]$procedure_id))
    check(identical(c(decode(a$representation$lower_bits),decode(a$representation$upper_bits)),mean(x)+c(-1,1)))
    check(identical(c(decode(b$representation$lower_bits),decode(b$representation$upper_bits)),mean(x)+1+c(-2,2)))
    check(a$membership==as.integer(abs(theta-mean(x))<=1)&&
          b$membership==as.integer(abs(theta-mean(x)-1)<=2))
    check(!a$registered_stochastic_admission&&!b$registered_stochastic_admission&&
          !a$aggregation_authorized&&!b$aggregation_authorized)
    stage<-"same-producer replay"
    check(identical(a,verify(receipt=a,s=s,scenario=sid,obs=obs,m=m2,confidence=c2)))
    stage<-"wrong-producer and mutation controls"
    err(verify(receipt=a,s=s,scenario=sid,method=bk,obs=obs,m=m2,confidence=c2),"INTERVAL_REPLAY")
    bad<-a;bad$procedure_id<-b$procedure_id
    err(verify(receipt=bad,s=s,scenario=sid,obs=obs,m=m2,confidence=c2),"INTERVAL_REPLAY")
    bad<-a;bad$receipt$role<-b$receipt$role
    err(verify(receipt=bad,s=s,scenario=sid,obs=obs,m=m2,confidence=c2),"INTERVAL_REPLAY")
}
stage<-"metadata refusals and final representation replay"
# Exact nominal metadata cannot move from one method to another.
bad<-m2;bad$entries[[3L]]$definition<-def
err(run(s,bad,c2),"ESTIMATOR_DEFINITION")
bad<-c2;bad$entries[[2L]]$target<-child("target",path("name","other"))
err(run(s,m2,bad),"PROCEDURE_TARGET")
sid<-names(q$scenarios)[1L];n<-as.integer(as.numeric(rows[[sid]]$n$literal));obs<-list(X=rep(0,n))
a<-fixture(s=s,scenario=sid,obs=obs,m=m2,confidence=c2,use="representation")
check(a$status=="RepresentedInterval"&&is.null(a$reference)&&is.null(a$membership))
err(verify(receipt=a,s=s,scenario=sid,obs=obs,m=m2,confidence=c2,use="covers"),"INTERVAL_REPLAY")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E5D-R2 SCOPED NATIVE INTEGRATED ESTIMATOR AND INTERVAL PASS; %d focused assertions; two distinct reusable definitions, 12 independently checked interval operands across six scenarios, producer and use isolation, no registered stochastic admission or general ST15/ST26 closure\n",k))

},error=function(e){
    cat("E5D-R2 UNEXPECTED FAILURE\n")
    print(list(stage=if(exists("stage",envir=.GlobalEnv,inherits=FALSE))get("stage",envir=.GlobalEnv) else "setup",
        assertions_completed=if(exists("k",envir=.GlobalEnv,inherits=FALSE))get("k",envir=.GlobalEnv) else NA_integer_,
        code=e$code,message=conditionMessage(e),class=class(e)))
    calls<-sys.calls();frames<-sys.frames()
    for(i in seq_along(calls)){
        calltxt<-paste(deparse(calls[[i]],width.cutoff=100L),collapse=" ")
        # Do not dump the enclosing script or raw source.
        if(nchar(calltxt)>500L)calltxt<-paste0(substr(calltxt,1L,500L),"...")
        cat("frame",i,calltxt,"\n")
        if(grepl("sl_5a_int|sl_f_integer",calltxt)&&!grepl("withCallingHandlers",calltxt,fixed=TRUE)){
            fr<-frames[[i]]
            for(nm in c("x","lo","hi","v","limit","positive","r")){
                if(exists(nm,envir=fr,inherits=FALSE)){
                    val<-tryCatch(get(nm,envir=fr,inherits=FALSE),error=function(e)list(unavailable=conditionMessage(e)))
                    cat("operand",nm,"typeof",typeof(val),"class",paste(class(val),collapse=","),"length",length(val),"\n")
                    if(length(val)<=12L)print(val)
                }
            }
        }
    }
    # No restart or condition suppression. Original error remains fatal.
})
