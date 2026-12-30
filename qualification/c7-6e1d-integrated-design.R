args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E1D assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
src<-charToRaw(enc2utf8(paste(c(
"design A {"," n : ℕ₊ = [20,50]"," σ : ℝ₊ = 2"," public(n, σ)","}",
"design B {"," n : ℕ₊ = [20,50]"," ν : ℕ₊ = 3"," public(n, ν)","}",
"design C {"," n : ℕ₊ = [50,100]"," σ : ℝ₊ = 2"," public(n)","}",
"design D {"," n : ℕ₊ = [50,100]"," ν : ℕ₊ = 3"," public(ν)","}",
"design M {"," n : ℕ₊ = 50"," z : ℕ₊ = 1"," public(z)","}",
"design Z {"," z : ℕ₊ = [1,2]"," public(z)","}",
"design E {"," n : ℕ₊ = [20,50]"," x : ℝ = [0,0.5]"," public(n)","}"
),collapse="\n")))
b<-function(a,b)list(normal=list(design=a,meaning="normal"),student=list(design=b,meaning="student"))
left<-b("A","B");right<-b("C","D")
alg<-function(op,r=NULL,f=NULL,l=left,max_rows=256L)fn("sl_c7_tagged_algebra_local")(src,profile,"e1d","r1",l,op,r,f,max_rows)
nums<-function(z,tag,n)sort(vapply(Filter(function(r)r$tag==tag,z$identity$assignments),function(r)as.numeric(r$assignment[[n]]$literal),numeric(1)),method="radix")
for(op in c("union","intersect","difference")){
 q<-alg(op,right);ex<-switch(op,union=c(20,50,100),intersect=50,difference=20)
 check(length(q$identity$assignments)==2L*length(ex))
 for(tag in c("normal","student"))check(identical(unname(nums(q,tag,"n")),as.numeric(ex)))
 check(identical(q$identity$schemas$normal$public_requested,list("n")))
 check(identical(q$identity$schemas$student$public_requested,list("ν")))
 check(!q$scientific_admission&&!q$authorization_granted&&!q$runnable&&!q$dispatch_authorized)
 check(isTRUE(fn("sl_c7_tagged_algebra_check_local")(q,src,profile,"e1d","r1",left,op,right)))
}
j<-alg("join",b("M","M"));check(length(j$identity$assignments)==2L)
for(tag in c("normal","student")){
 check(identical(unname(nums(j,tag,"n")),50)&&identical(unname(nums(j,tag,"z")),1))
 check(!"n" %in% unlist(j$identity$schemas[[tag]]$public_requested)&&"z" %in% unlist(j$identity$schemas[[tag]]$public_requested))
}
cross<-alg("cross",b("Z","Z"));check(length(cross$identity$assignments)==8L)
for(tag in c("normal","student"))check(identical(unname(nums(cross,tag,"z")),c(1,1,2,2)))
pr<-alg("project",f=list(normal="n",student="n"))
check(length(pr$identity$assignments)==4L&&all(vapply(pr$identity$assignments,function(x)identical(names(x$assignment),"n"),logical(1))))
key<-function(...) {x<-enc2utf8(c(...));paste0(paste0(nchar(x,type="bytes"),":",x),collapse="")}
expected<-unlist(lapply(c("normal","student"),function(tag)vapply(c("2","5"),function(d)key("tagged_scenario",tag,key("scenario","n","PositiveInteger","1",d,"1")),character(1))),use.names=FALSE)
check(setequal(names(pr$identity$assignments),expected))
empty<-alg("project",f=list(normal=character(),student=character()))
check(length(empty$identity$assignments)==2L&&all(vapply(empty$identity$assignments,function(x)length(x$assignment)==0L,logical(1))))
none<-alg("difference",left);check(length(none$identity$assignments)==0L&&identical(names(none$identity$schemas),c("normal","student")))
bad<-right;bad$student$meaning<-"other";err(alg("union",bad),"DESIGN_TAGS")
err(alg("union",right[-1L]),"DESIGN_TAGS")
err(alg("union",b("M","M")),"DESIGN_SCHEMA")
err(alg("cross",right),"DESIGN_SCHEMA")
err(alg("project",f=list(normal="ν",student="n")),"DESIGN_SCHEMA")
err(alg("project",f=list(normal="n")),"DESIGN_TAGS")
err(alg("cross",b("Z","Z"),max_rows=6L),"DESIGN_RESOURCE")
bad<-pr;bad$identity$schemas$normal$public_requested<-list("σ")
err(fn("sl_c7_tagged_algebra_check_local")(bad,src,profile,"e1d","r1",left,"project",factors=list(normal="n",student="n")),"DESIGN_REPLAY")
# Selected-scenario weighting, exact arithmetic independent of multiplicity.
coord<-list(n=list(kind="finite",values=list("20","50")),x=list(kind="interval",lower="-1",upper="1",closed=c(TRUE,FALSE)))
sel<-list(list(n="20",x="0.25"),list(n="50",x="-0.25"),list(n="20",x="0.25"))
k1<-key("scenario","n","PositiveInteger","1","2","1","x","Real","1","25","-2")
k2<-key("scenario","n","PositiveInteger","1","5","1","x","Real","-1","25","-2")
weights<-setNames(list("0.25","0.75"),c(k1,k2));values<-setNames(list("2","6"),c(k1,k2))
mk<-function(selection=sel,w=weights)fn("sl_c7_selected_measure_local")(src,profile,"e1d","r1","E",coord,"domain","supplied_ordered",selection,"fixture",w,"scientific weights")
preview<-function(m,selection=sel,w=weights,v=values)fn("sl_c7_selected_weighted_preview_local")(m,src,profile,"e1d","r1","E",coord,"domain","supplied_ordered",selection,"fixture",w,"scientific weights","Score",v)
m<-mk();z<-preview(m)
check(m$selection$identity$selection_count==3L&&m$selection$identity$distinct_count==2L&&m$selection$identity$multiplicity[[k1]]==2L)
check(identical(z$exact,c(5,1))&&z$value==5&&z$value!=(2+6+2)/3)
check(!m$global_domain_inference&&!m$scientific_admission&&!z$scientific_admission&&!z$uncertainty_authorized)
reversed<-rev(sel[-3L]);m2<-mk(reversed)
check(m2$measure_id!=m$measure_id&&preview(m2,reversed)$value==z$value)
err(mk(w=weights[1L]),"DESIGN_WEIGHT_ALIGNMENT")
err(preview(m,v=values[1L]),"DESIGN_WEIGHT_ALIGNMENT")
err(preview(m,reversed),"DESIGN_REPLAY")
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E1D SCOPED NATIVE INTEGRATED DESIGN PASS; %d focused assertions; branchwise tagged algebra, independent exact identities, selected-set scientific measure and refusal controls; LC46 general scope remains open\n",k))
