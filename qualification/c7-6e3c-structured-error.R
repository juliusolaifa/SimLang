args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C7.6E3C assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
err<-function(x,code=NULL){e<-tryCatch(force(x),error=function(e)e);check(inherits(e,"error")&&(is.null(code)||identical(e$code,code)))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind<-RNGkind()
raw<-function(s)charToRaw(enc2utf8(s))
fixture<-function(ns="[2,3]",vector_expr="X",matrix_expr="matrix([[2,-1],[3,0]])",formal="ℝ(n)")
paste(c("generate G {","input n : ℕ₊","input mu : ℝ","X ~ Normal(mu,1) : n","observe(X)","}",
"method V {","input n : ℕ₊","input X : ℝ(n)",paste0("target T : ",formal),paste0("output est : Estimate(T) = ",vector_expr),"}",
"method Mat {","target T : PSD(2)",paste0("output est : Estimate(T) = ",matrix_expr),"}",
"study S {",'aims { "Structured source-bound estimate and error fixture." }',"design {",paste0("n : ℕ₊ = ",ns),"mu : ℝ = [0,1]","public(n)","}",
"generate = G(n=context.n,mu=context.mu)","targets {","v : ℝ(n) = zero(n)","C : PSD(2) = matrix([[1,1],[1,1]])","}",
"method A = V(n=context.n,X=observed.X,T=targets.v)","method B = Mat(T=targets.C)","evaluate { rmse(A.est) }","replication {","seed = 2026","replicates = 2","}","}"),collapse="\n")
src<-fixture();run<-function(s=src,rev="r1")fn("sl_c7_structured_methods_local")(raw(s),profile,"e3c",rev,"S")
z<-run();reg<-z$targets$registry
check(length(z$scenarios)==4L&&!z$runnable&&!z$scientific_admission&&!z$dispatch_authorized)
scalar<-fn("sl_b_scalar");arr<-fn("sl_b_array");type<-fn("sl_c_type");dim<-fn("sl_c_dim")
make<-function(d,v)arr(as.integer(d),lapply(as.list(v),scalar))
relation<-function(a,b,ref)fn("sl_d_relation")(reg,"error",a,b,ref)
preview<-function(rel,a,b)fn("sl_c7_structured_error_preview_local")(reg,rel,a,b,profile)
sourcepreview<-function(sid,key,values,output="est")fn("sl_c7_structured_source_error_local")(raw(src),profile,"e3c","r1","S",sid,key,output,values)
vals<-function(q)fn("sl_c4_values")(q$calculation$outcome)
for(sid in names(z$scenarios)){
 s<-z$scenarios[[sid]];m<-s$methods
 n<-as.integer(as.numeric(z$targets$inputs$design$assignments[[sid]]$n$literal))
 check(length(m)==2L)
 a<-m[[1L]]$ports$est$role;b<-m[[2L]]$ports$est$role
 v<-z$targets$scenarios[[sid]][[fn("sl_key_token")(a$identity$key)]]
 C<-z$targets$scenarios[[sid]][[fn("sl_key_token")(b$identity$key)]]
 check(identical(a$identity,v$identity)&&identical(b$identity,C$identity))
 check(identical(a$carrier,type("Real",list(dim(n))))&&identical(b$carrier,type("Real",list(dim(2L),dim(2L)))))
 check(C$carrier$domain=="PSD"&&b$carrier$domain=="Real")
 check(isTRUE(fn("sl_d_role_check")(reg,a))&&isTRUE(fn("sl_d_role_check")(reg,b)))
 check(is.null(m[[1L]]$ports$est$value)&&!m[[1L]]$ports$est$admitted&&!m[[2L]]$authorization_granted)
 e<-make(n,as.character(seq_len(n)-2L));f<-make(c(2L,2L),c("2","-1","3","0"))
 r<-relation(a,v$truth,v$reference);p<-preview(r,e,v$represented$value)
 check(p$status=="ConditionalExactError"&&identical(vals(p),as.numeric(seq_len(n)-2L)))
 check(!p$scientific_admission&&!p$reference_admission&&!p$aggregation_authorized&&!p$dispatch_authorized)
 check(identical(r$result_carrier,a$carrier)&&!r$runnable)
 R<-relation(b,C$truth,C$reference);P<-preview(R,f,C$represented$value)
 check(P$status=="ConditionalExactError"&&identical(vals(P),c(1,-2,2,-1)))
 check(identical(R$result_carrier,b$carrier))
 check(identical(sourcepreview(sid,m[[1L]]$owner,e)$preview,p))
 check(identical(sourcepreview(sid,m[[2L]]$owner,f)$preview,P))
 check(preview(r,make(c(n,1L),rep("0",n)),v$represented$value)$status=="InvalidRepresentation")
 check(preview(r,make(n,rep("0.1",n)),v$represented$value)$status=="UnresolvedExactArithmetic")
 check(preview(R,f,make(c(2L,2L),c("1","2","2","1")))$status=="InvalidRepresentation")
 check(preview(R,f,make(c(2L,2L),c("0.5","0","0","0.5")))$status=="UnresolvedRepresentation")
 bad<-R;bad$result_carrier<-a$carrier;err(preview(bad,f,C$represented$value),"STRUCTURED_RELATION")
 bad<-C$reference;bad$form<-"Bounded";err(relation(b,C$truth,bad),"REFERENCE_FORM")
 bad<-C$reference;bad$admission<-"verified";err(relation(b,C$truth,bad),"REFERENCE_FORM")
 err(relation(a,C$truth,C$reference),"TARGET_ALIGNMENT")
}
s1<-z$scenarios[[1L]];s2<-z$scenarios[[2L]]
a<-s1$methods[[1L]]$ports$est$role
b<-z$targets$scenarios[[2L]][[fn("sl_key_token")(a$identity$key)]]
err(relation(a,b$truth,b$reference),"TARGET_ALIGNMENT")
sid<-names(z$scenarios)[1L];m<-s1$methods[[1L]]
err(sourcepreview(sid,m$owner,make(2L,c("0","0")),"absent"),"STRUCTURED_METHOD_PORT")
bad<-m$owner;bad$revision<-"r2";err(sourcepreview(sid,bad,make(2L,c("0","0"))),"STRUCTURED_METHOD_PORT")
err(run(fixture(vector_expr="mean(X)")),"TEMPLATE_PORT_CARRIER")
err(run(fixture(vector_expr="vector([1,2,3,4])")),"TEMPLATE_PORT_CARRIER")
err(run(fixture(matrix_expr="vector([1,2])")),"TEMPLATE_PORT_CARRIER")
err(run(fixture(formal="ℝ(4)")),"TEMPLATE_TARGET_CARRIER")
err(run(fixture(vector_expr="T")),"TEMPLATE_BODY_REFERENCE")
err(run(fixture(ns="[]")),"STRUCTURED_METHOD_PROFILE")
# Preserve scalar error descriptor from previous common I3D constructor.
old<-new.env(parent=asNamespace("SimLang"));sys.source(file.path(root,"c7-6e3a","roles-before.R"),old)
rr<-fn("sl_registry")("scalar_reference")
sk<-fn("sl_key")("study","study","r1");tk<-fn("sl_key")("target","target","r1");mk<-fn("sl_key")("method","method","r1")
rec<-fn("sl_record");add<-fn("sl_reg_add")
rr<-add(rr,rec(sk,list(name="study")));rr<-add(rr,rec(mk,list(name="method")))
rr<-add(rr,rec(tk,fn("sl_d_target_contract")("estimand",type("Real"),list(tag="number",value="0"),list(),"scenario","original","scalar")))
i<-fn("sl_d_instance")(rr,tk,list(),fn("sl_d_scope")(sk,"scenario"))
q<-list(port=fn("sl_d_port")(rr,mk,"est"),scale="original",coordinates="scalar")
a<-fn("sl_d_role")(rr,"Estimate",i,type("Real"),q);b<-fn("sl_d_role")(rr,"Truth",i,type("Real"));ref<-fn("sl_d_reference")(rr,i,"Exact","fixture","fixture")
check(identical(fn("sl_d_relation")(rr,"error",a,b,ref),old$sl_d_relation(rr,"error",a,b,ref)))
check(identical(before,seed())&&identical(kind,RNGkind()))
cat(sprintf("C7.6E3C SCOPED NATIVE STRUCTURED RELATIONS PASS; %d focused assertions; source-bound resolved estimate ports, independent vector/matrix subtraction, exactness/shape/reference controls and scalar parity; general ST03 remains open\n",k))
