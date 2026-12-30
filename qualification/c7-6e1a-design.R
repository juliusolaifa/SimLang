args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E1A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(x)charToRaw(enc2utf8(x))
src<-raw(paste(c('design A {',' n : ℕ₊ = [20,50,20]',' σ : ℝ₊ = 2',' public(n)','}',
 'design B {',' n : ℕ₊ = [20,50]',' ν : ℕ₊ = 3',' public(ν)','}',
 'design P = project(A, factors = ["n"])','design Q = project(B, factors = ["n"])',
 'design U = union(P,Q)','design E {',' n : ℕ₊ = [20]',' where n < 10','}',
 'design Conflict {',' n : ℝ = [20,50]','}'),collapse="\n"))
resolve<-function(n)fn("sl_c13f_resolve")(src,profile,"e1","r1",n)
branches<-list(normal=list(design="A",meaning="normal mechanism"),student=list(design="B",meaning="Student mechanism"))
tagged<-function(b=branches,s=src,rev="r1",cap=256L)fn("sl_c7_tagged_design_local")(s,profile,"e1",rev,b,cap)
z<-tagged();rows<-z$identity$assignments
check(length(rows)==4L&&length(unique(names(rows)))==4L)
check(identical(z,tagged(rev(branches))))
check(isTRUE(fn("sl_c7_tagged_design_check_local")(z,src,profile,"e1","r1",branches)))
key<-function(...) {x<-enc2utf8(c(...));paste0(paste0(nchar(x,type="bytes"),":",x),collapse="")}
# Construct expected rows independently, no design key helper.
ref<-list()
for(tag in c("normal","student"))for(n in c(20,50)){
 fields<-if(tag=="normal")c("n","σ")else c("n","ν")
 vals<-if(tag=="normal")c(n,2)else c(n,3)
 domain<-if(tag=="normal")c("PositiveInteger","PositiveReal")else rep("PositiveInteger",2L)
 parts<-"scenario"
 for(j in seq_along(fields)){
  # n=20,50 has canonical digits 2,5 and exponent 1.
  parts<-c(parts,fields[j],domain[j],"1",if(j==1L)as.character(n/10)else as.character(vals[j]),if(j==1L)"1"else"0")
 }
 id<-do.call(key,as.list(parts));ref[[key("tagged_scenario",tag,id)]]<-c(tag=tag,n=as.character(n))
}
check(setequal(names(rows),names(ref)))
for(id in names(rows)){
 r<-rows[[id]];q<-ref[[id]]
 check(identical(r$tag,unname(q["tag"]))&&as.numeric(r$assignment$n$literal)==as.numeric(q["n"]))
 check(if(r$tag=="normal")identical(names(r$assignment),c("n","σ"))&&is.null(r$assignment$ν) else identical(names(r$assignment),c("n","ν"))&&is.null(r$assignment$σ))
}
check(identical(z$identity$schemas$normal$public_requested,list("n"))&&identical(z$identity$schemas$student$public_requested,list("ν")))
check(!z$authorization_granted&&!z$scientific_admission&&!z$runnable&&!z$dispatch_authorized)
check(length(resolve("U")$assignments)==2L)
same<-list(a=list(design="P",meaning="population A"),b=list(design="P",meaning="population B"))
check(length(tagged(same)$identity$assignments)==4L)
empty<-c(branches,list(empty=list(design="E",meaning="empty alternative")))
check(length(tagged(empty)$identity$assignments)==4L&&"empty" %in% names(tagged(empty)$identity$schemas))
bad<-branches;bad$student$design<-"Conflict";err(tagged(bad),"DESIGN_SCHEMA")
bad<-branches;bad$normal$meaning<-"";err(tagged(bad))
bad<-branches;names(bad)<-c("normal","normal");err(tagged(bad),"DESIGN_TAGS")
err(tagged(cap=3L),"DESIGN_RESOURCE")
bad<-z;bad$identity$schemas$student$public_requested<-list("n","ν")
err(fn("sl_c7_tagged_design_check_local")(bad,src,profile,"e1","r1",branches),"DESIGN_REPLAY")
check(z$design_id!=tagged(rev="r2")$design_id)
p<-resolve("P");ids<-names(p$assignments)
n<-vapply(p$assignments,function(r)as.numeric(r$n$literal),numeric(1))
w<-setNames(as.list(ifelse(n==20,"0.75","0.25")),ids)
mse<-setNames(as.list(ifelse(n==20,"0.04","0.16")),ids)
rmse<-setNames(as.list(ifelse(n==20,"0.2","0.4")),ids)
measure<-function(weights=w,design="P",meaning="population of configurations",b=NULL,rev="r1")
 fn("sl_c7_design_measure_local")(src,profile,"e1",rev,design,weights,meaning,branches=b)
preview<-function(m,values=mse,weights=w,metric="MSE",design="P",b=NULL)
 fn("sl_c7_design_weighted_preview_local")(m,src,profile,"e1","r1",design,weights,"population of configurations",metric,values,branches=b)
m<-measure();v<-preview(m)
check(all(v$exact==c(7,100))&&abs(v$value-0.07)<1e-15)
check(all(preview(m,rmse,metric="RMSE")$exact==c(1,4)))
check(abs(sqrt(v$value)-0.25)>0.01)
allocation<-ifelse(n==20,1000,3000);check(abs(sum(allocation*as.numeric(unlist(mse)))/sum(allocation)-0.13)<1e-15)
check(!m$scientific_admission&&!m$runnable&&!v$scientific_admission&&!v$uncertainty_authorized&&!v$dispatch_authorized)
check(identical(m,measure(rev(w))))
check(identical(v,preview(m,rev(mse))))
check(identical(m,measure(setNames(as.list(ifelse(n==20,"0.750","0.250")),ids))))
# Weights are exact and must sum to one, never normalized implicitly.
bad<-w;bad[[1L]]<-"0.1";err(measure(bad),"DESIGN_WEIGHT_NORMALIZATION")
bad<-w;bad[[1L]]<-"-0.1";err(measure(bad),"DESIGN_WEIGHT_DOMAIN")
err(measure(w[-1L]),"DESIGN_WEIGHT_ALIGNMENT")
bad<-w;names(bad)[1L]<-"foreign";err(measure(bad),"DESIGN_WEIGHT_ALIGNMENT")
bad<-w;bad[[1L]]<-0.75;err(measure(bad),"DESIGN_WEIGHT_VALUE")
err(preview(m,mse[-1L]),"DESIGN_WEIGHT_ALIGNMENT")
bad<-m;bad$identity$weights[[1L]]<-c(1,1);err(preview(bad),"DESIGN_REPLAY")
err(preview(m,weights=rev(setNames(rev(w),ids))),"DESIGN_REPLAY")
check(m$measure_id!=measure(rev="r2")$measure_id)
zero<-setNames(as.list(ifelse(n==20,"1","0")),ids);check(abs(preview(measure(zero),weights=zero)$value-0.04)<1e-15)
tw<-setNames(rep(list("0.25"),4L),names(rows))
tv<-setNames(lapply(rows,function(r)if(r$tag=="normal")"2"else"6"),names(rows))
tm<-measure(tw,NULL,b=branches);t<-preview(tm,tv,tw,"MSE",NULL,branches)
check(all(t$exact==c(4,1))&&t$value==4)
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E1A SCOPED NATIVE FINITE WEIGHTED AND TAGGED DESIGN PASS; %d focused assertions; independent typed tagged identity and exact weighted arithmetic; no general native syntax, continuous/adaptive selection, scientific admission or dispatch\n",k))
