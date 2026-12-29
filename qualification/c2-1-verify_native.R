args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
nassert<-0L
check<-function(ok){if(!isTRUE(ok))stop(sprintf("C2.1 assertion %d failed: %s",nassert+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);nassert<<-nassert+1L}
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
# Replay the exact C1 runner, and affected independent W1C suites.
for(script in c("c1-6c-verify_native.R","verify_native_W1C1.R","verify_native_W1C2.R","verify_native_W1C3.R","verify_native_W1C4.R")){
    status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,script)),shQuote(root),shQuote(lib)))
    check(identical(status,0L))
}
refdir<-file.path(root,"c2-1-reference")
# Frozen C1 source copies are loaded ONLY in an isolated qualification environment.
# Their exact hashes are embedded here, not taken from the candidate catalog.
hashes<-c("operations.R"="a601c989e2d775be3e3fa7908890eb8ffa3844815f99cceb4437e78d75b9a82e","w1c-contracts.R"="530e0b77e37217a1160dab1932e5fd34d28328193e15d5c2663226fa3f181980","SIGNATURE_INVENTORY.tsv"="acbe9999351976c4a761804254a52aed6ff943bbe0022fcc4e1484d85de40576")
for(p in names(hashes))check(identical(digest::digest(file=file.path(refdir,p),algo="sha256",serialize=FALSE),unname(hashes[[p]])))
old<-new.env(parent=ns)
sys.source(file.path(refdir,"operations.R"),envir=old)
sys.source(file.path(refdir,"w1c-contracts.R"),envir=old)
base<-old$sl_c_catalog();extended<-old$sl_w1c_catalog()
catalog<-fn("sl_c2_catalog");registry<-fn("sl_c2_registry");lookup<-fn("sl_c2_lookup");discover<-fn("sl_c2_discover")
path<-fn("sl_i3_path");key<-fn("sl_key");getrec<-fn("sl_reg_get")
check(length(base)==52L&&length(extended)==55L)
check(identical(catalog("I3C"),base))
check(identical(catalog("W1C"),extended))
check(identical(catalog(),extended))
check(identical(fn("sl_c_catalog")(),base))
check(identical(fn("sl_w1c_catalog")(),extended))
check(identical(fn("sl_c_registry")(),old$sl_c_registry()))
check(identical(registry("I3C"),old$sl_c_registry()))
check(identical(registry("canonical"),registry("W1C")))
check(isTRUE(fn("sl_reg_check")(registry())))
check(identical(fn("sl_reg_extend")(registry("I3C"),registry()),registry()))
# Independent C2.0 form/id/revision/rule inventory; no inferred call/binder aliases.
inv<-read.delim(file.path(refdir,"SIGNATURE_INVENTORY.tsv"),colClasses="character",quote="",comment.char="",check.names=FALSE)
check(nrow(inv)==55L)
tokens<-mapply(path,inv$form,inv$id,USE.NAMES=FALSE)
check(!anyDuplicated(tokens)&&setequal(tokens,names(extended)))
check(sum(inv$origin=="I3C")==52L&&sum(inv$origin=="W1C1")==3L)
r<-registry()
for(i in seq_len(nrow(inv))){
    sig<-lookup(inv$form[i],inv$id[i],inv$revision[i])
    check(identical(sig,extended[[tokens[i]]]))
    check(identical(sig$rule,inv$rule[i])&&identical(sig$realization,"unqualified"))
    rec<-getrec(r,key("operation",tokens[i],inv$revision[i]),"operation")
    check(identical(rec$payload,sig)&&length(rec$dependencies)==0L)
}
check(!identical(lookup("unary","+","r1"),lookup("binary","+","r1")))
check(!identical(lookup("call","sum","r1"),lookup("binder","sum","r1")))
check(!identical(lookup("call","product","r1"),lookup("binder","product","r1")))
err(catalog("missing"),"CATALOG_PROFILE")
err(catalog(NA_character_),"CATALOG_PROFILE")
err(catalog(c("I3C","W1C")),"CATALOG_PROFILE")
err(lookup("call","mean","r2"),"OPERATION_REVISION")
err(lookup("call","sd","r1","I3C"),"UNKNOWN_OPERATION")
err(lookup("binder","mean","r1"),"UNKNOWN_OPERATION")
err(lookup("call","not_a_registered_operation","r1"),"UNKNOWN_OPERATION")
# Existing backend catalog payloads and ordering must remain exact.
for(name in c("sl_b4_catalog","sl_c4_catalog","sl_d4_catalog")){
    backend<-fn(name)
    check(identical(backend(),backend(base)))
    check(identical(backend(catalog("I3C")),backend(extended)))
}
for(p in c("I3C","W1C","canonical")){
    d<-discover(p);cat<-catalog(p)
    check(identical(d$registry,registry(p)))
    check(identical(names(d$entries),names(cat)))
    check(!d$dispatch_authorized&&!d$scientific_admission&&!d$realization_authorized)
    views<-list(scalar=fn("sl_b4_catalog")(cat),array=fn("sl_c4_catalog")(cat),statistical=fn("sl_d4_catalog")(cat))
    for(t in names(cat)){
        e<-d$entries[[t]];sig<-cat[[t]]
        check(identical(getrec(d$registry,e$key,"operation")$payload,sig))
        expect<-names(views)[vapply(views,function(v)t %in% names(v),logical(1))]
        check(identical(e$inherited_backend_views,as.list(expect)))
        check(p %in% unlist(e$signature_profiles,use.names=FALSE)&&!e$dispatch_authorized&&!e$scientific_admission&&!e$realization_authorized)
    }
}
d<-discover()
for(id in c("integrate","argmin","argmax")){
    e<-d$entries[[path("binder",id)]]
    check(length(e$inherited_backend_views)==0L&&!e$realization_authorized)
}
for(id in c("sd","quantile","interval")){
    e<-d$entries[[path("call",id)]]
    check(length(e$inherited_backend_views)==0L&&is.character(e$legacy_w1c_entry)&&!e$realization_authorized)
}
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C2.1 SCOPED NATIVE CANONICAL OPERATION REGISTRY PASS; %d focused assertions plus inherited C1 and W1C compatibility suites; 52+3 exact signatures, exact frozen catalog replay, revision/profile refusal and non-dispatching backend discovery; no numerical algorithms or scientific admission changed\n",nassert))
