args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
ns<-asNamespace("SimLang");fn<-function(n)get(n,ns)
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C5.4 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x)inherits(tryCatch(force(x),error=function(e)e),"error")
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
old<-new.env(parent=ns)
for(p in c("serial.R","orchestration.R","w1g-ledger.R","w2g-ledger.R","w3e-ledger.R","w4d-ledger.R")){
 h<-readLines(file.path(root,"c5-4-reference","SHA256SUMS"))
 check(paste(digest::digest(file=file.path(root,"c5-4-reference",p),algo="sha256",serialize=FALSE),p,sep="  ") %in% h)
 sys.source(file.path(root,"c5-4-reference",p),old)
}
# Synthetic event-state contract, not scientific evidence. Compare
# predecessor transitions and exact stored bytes with unchanged schemas.
plan<-list(plan_id=paste(rep("a",64L),collapse=""),identity=list(declared_units=3L))
header<-fn("sl_w1g3_header")(plan);base<-fn("sl_c5_event_base");append0<-fn("sl_c5_event_append_local")
validate<-function(x,plan,slot)fn("sl_w1b_need")(identical(x,list(slot=slot,value=as.double(slot+1L))),"FIXTURE","exact fixture required")
execute<-function(slot)list(slot=slot,value=as.double(slot+1L))
scan<-function(path)fn("sl_c5_event_scan_local")(path,plan,header,validate)
run<-fn("sl_c5_event_run_local")
dirs<-replicate(2L,tempfile("c5-4-"))
s<-fn("sl_c5_event_start_local")(dirs[1],header);dir.create(dirs[2]);old$sl_w1g3_publish(file.path(dirs[2],"header.rds"),header)
check(identical(s,old$sl_w1g3_base(header))&&identical(s,scan(dirs[1])))
oldrun<-function(s,slots,retry)old$sl_fixed_ledger_run_local(dirs[2],plan,s,slots,retry,validate,execute)
a<-run(dirs[1],plan,s,c(2L,0L),FALSE,validate,execute);b<-oldrun(s,c(2L,0L),FALSE)
check(identical(a,b)&&identical(a,scan(dirs[1])))
check(identical(a$status,c("Recorded","Pending","Recorded")))
a<-append0(dirs[1],plan,a,"begin",1L,1L,list(retry=FALSE),validate)
b<-old$sl_w1g3_append_local(dirs[2],plan,b,"begin",1L,1L,list(retry=FALSE),validate)
check(identical(a,b)&&identical(a,scan(dirs[1])))
a<-append0(dirs[1],plan,a,"interrupt",1L,1L,list(reason="fixture"),validate)
b<-old$sl_w1g3_append_local(dirs[2],plan,b,"interrupt",1L,1L,list(reason="fixture"),validate)
check(identical(a,b))
check(err(run(dirs[1],plan,a,1L,FALSE,validate,execute)))
a<-run(dirs[1],plan,a,1L,TRUE,validate,execute);b<-oldrun(b,1L,TRUE)
check(identical(a,b)&&identical(a,scan(dirs[1]))&&sum(a$attempts)==4L)
for(f in list.files(dirs[1]))check(identical(readBin(file.path(dirs[1],f),"raw",n=1024^2),readBin(file.path(dirs[2],f),"raw",n=1024^2)))
check(err(run(dirs[1],plan,a,1L,TRUE,validate,execute)))
# No silent replacement, validation failures interrupt and stop batch.
path<-tempfile("c5-4-fail-");z<-fn("sl_c5_event_start_local")(path,header)
calls<-integer()
z<-run(path,plan,z,0:2,FALSE,validate,function(slot){calls<<-c(calls,slot);if(slot==1L)list(bad=TRUE)else execute(slot)})
check(identical(calls,0:1)&&identical(z$status,c("Recorded","Interrupted","Pending")))
check(z$sequence==4L&&is.null(z$active)&&identical(z,scan(path)))
check(identical(readRDS(file.path(path,"e-000004.rds"))$record$detail$reason,"executor_error:FIXTURE"))
z<-run(path,plan,z,1L,TRUE,validate,execute)
check(z$status[2L]=="Recorded"&&z$attempts[2L]==2L)
# Readback mismatch cannot publish a new record; existing path immutable.
f<-file.path(path,"fixture.rds")
publish<-fn("sl_c5_publish_new_local");need<-fn("sl_w1b_need")
check(err(publish(f,list(a=1L),".fixture-",function(p)list(a=2L),need,"EXISTS","INTEGRITY","PUBLISH"))&&!file.exists(f))
check(!any(startsWith(list.files(path,all.files=TRUE),".fixture-")))
publish(f,list(a=1L),".fixture-",readRDS,need,"EXISTS","INTEGRITY","PUBLISH")
check(err(publish(f,list(a=2L),".fixture-",readRDS,need,"EXISTS","INTEGRITY","PUBLISH"))&&identical(readRDS(f),list(a=1L)))
unlink(c(dirs,path),recursive=TRUE)
# Actual I5E full-replay snapshot and duplicate/conflict policy remain
# separate from the compact-event structural restore model.
profile<-fn("sl_installed_profile")()
source<-paste(c(
"study ScalarMean {",
"    aims { \"Estimate a normal mean.\" }",
"    design {",
"        n : ℕ₊ = 3",
"        μ : ℝ = [0, 1]",
"        σ : ℝ₊ = 2",
"        public(n)",
"    }",
"    generate {",
"        X ~ Normal(μ, σ²) : n",
"        observe(X)",
"    }",
"    targets { center : ℝ = μ }",
"    method Mean {",
"        m = mean(X)",
"        output μ̂ : Estimate(center) = m",
"    }",
"    evaluate {",
"        B = bias(Mean.μ̂)",
"        R = rmse(Mean.μ̂)",
"    }",
"    replication {",
"        seed = 2026",
"        replicates = 1",
"    }",
"}"),collapse="\n")
Encoding(source)<-"UTF-8"



proc<-"fixed_iid_normal_mean_delta_v1"
s<-fn("sl_6d_start")(source,"c5custody","r1",proc,2L,profile)
s<-fn("sl_6d_run")(s,profile=profile)
f<-tempfile("c5-i5e-");g<-tempfile("c5-i5e-old-")
fn("sl_5e_save")(s,f,profile);old$sl_5e_save(s,g,profile)
check(identical(fn("sl_5e_restore")(f,profile),s)&&identical(readBin(f,"raw",n=64*1024^2),readBin(g,"raw",n=64*1024^2)))
sel<-s$units[[1L]]$selector;r<-s$units[[1L]]$accepted
a<-fn("sl_5e_begin")(s,sel,TRUE,profile)
b<-fn("sl_5e_submit")(a,a$active,r,profile)
check(tail(b$attempts,1L)[[1L]]$status=="Duplicate"&&identical(b$units[[1L]]$accepted,r))
check(identical(fn("sl_5e_project")(b,profile),fn("sl_5e_project")(s,profile)))
unlink(c(f,g))
for(f in c("w1g3-verify_native.R","w4d3a-verify_native.R"))
 check(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C5.4 SCOPED NATIVE SERIAL EVENT CUSTODY PASS; %d focused assertions; exact parent state/event bytes, explicit validation interruption, no-overwrite publication, actual I5E full replay and duplicate policy, W1G3/W4D3A with W3E3/W2G3/W4C3 regressions; no concurrency or crash durability\n",k))
