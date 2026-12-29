args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.5A assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
raw<-function(s)charToRaw(enc2utf8(s))
resolve<-function(s,rev="r1")fn("sl_c15a_resolve")(raw(s),profile,"c15a",rev,"CustomMetric")
err<-function(expr,code){e<-tryCatch(force(expr),error=function(e)e);check(inherits(e,"error")&&identical(e$code,code))}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-4d-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
txt<-rawToChar(sl_read(file.path(root,"wave2","CustomMetric.study.siml")));Encoding(txt)<-"UTF-8"
method0<-paste(c("    method Mean {","        output \u03bc\u0302 : Estimate(center) = mean(X)","    }"),collapse="\n")
method1<-"    method Mean = MeanTemplate(n=context.n,X=observed.X,T=targets.center)"
src<-paste(sub(method0,method1,txt,fixed=TRUE),
    "method MeanTemplate {\n input n : \u2115\u208a\n input X : \u211d(n)\n target T : \u211d\n a = mean(X)\n output \u03bc\u0302 : Estimate(T) = a\n}",sep="\n")
q<-resolve(src);a<-q$analysis;g<-a$graph
# Independent reference graph from source names and exact registered keys.
key<-fn("sl_key");path<-fn("sl_i3_path");token<-fn("sl_key_token")
scope<-path("c15a","study","CustomMetric")
child<-function(kind,n)key(kind,path(scope,kind,n),"r1")
mod<-function(kind,n)key(kind,path("c15a","module",n),"r1")
id<-function(k,...)path(token(k),...)
dk<-child("design","component");gk<-child("generator","component")
tk<-child("target",path("name","center"));mk<-child("method","Mean")
ek<-child("evaluation",path("name","R"));uk<-child("evaluation",path("name","U"))
td<-mod("method","MeanTemplate");mt<-mod("metric","RootMeanSquaredError")
N<-id(dk,"factor","n");M<-id(dk,"factor","\u03bc");S<-id(dk,"factor","\u03c3")
D<-id(dk,"selection");GN<-id(gk,"input","n");GM<-id(gk,"input","\u03bc");GS<-id(gk,"input","\u03c3")
X<-id(gk,"local","X");O<-id(gk,"observed","X");T<-id(tk,"target")
MD<-id(td,"definition");IN<-id(mk,"input","n");IX<-id(mk,"input","X")
L<-id(mk,"local","a");P<-id(mk,"port","\u03bc\u0302")
MT<-id(mt,"definition");R<-id(ek,"evaluation");F<-id(ek,"reference_request");U<-id(uk,"evaluation")
expected_nodes<-c(N,M,S,D,GN,GM,GS,X,O,T,MD,IN,IX,L,P,MT,R,F,U)
expected_edges<-list(c(D,N,"value"),c(D,M,"value"),c(D,S,"value"),
 c(GN,N,"value"),c(GM,M,"value"),c(GS,S,"value"),
 c(GN,D,"validation"),c(GM,D,"validation"),c(GS,D,"validation"),
 c(X,D,"validation"),c(X,GM,"stochastic"),c(X,GS,"stochastic"),c(X,GN,"stochastic"),c(X,GN,"type"),
 c(O,X,"value"),c(T,D,"validation"),c(T,M,"value"),
 c(IN,MD,"template"),c(IN,N,"value"),c(IX,MD,"template"),c(IX,O,"value"),c(IX,IN,"type"),
 c(L,MD,"template"),c(L,IX,"value"),c(P,MD,"template"),c(P,T,"identity"),c(P,L,"value"),
 c(F,T,"value"),c(R,MT,"template"),c(R,T,"identity"),c(R,P,"value"),c(R,F,"value"),c(U,R,"value"))
edge_token<-function(e)path(e[1],e[2],e[3])
check(identical(names(g$nodes),sort(expected_nodes,method="radix")))
check(identical(names(g$edges),sort(vapply(expected_edges,edge_token,character(1)),method="radix")))
check(identical(a,fn("sl_e_analyze")(g)))
order<-unlist(a$order,use.names=FALSE)
for(e in expected_edges){
    if(e[3] %in% fn("sl_e_ordering"))check(match(e[2],order)<match(e[1],order))
}
check(identical(g$nodes[[X]]$effect,"stochastic"))
check(all(c(N,M,S,X,O,IX,L) %in% unlist(a$ancestors[[P]],use.names=FALSE)))
check(!T %in% unlist(a$ancestors[[P]],use.names=FALSE)&&!MD %in% unlist(a$ancestors[[P]],use.names=FALSE))
check(all(c(T,F,P) %in% unlist(a$ancestors[[R]],use.names=FALSE)))
check(!MT %in% unlist(a$ancestors[[R]],use.names=FALSE))
check(all(vapply(a$hoisting,function(x)!x$authorized&&x$status=="withheld",logical(1))))
check(all(lengths(a$provenance)==0L))
check(!q$runnable&&!q$authorization_granted&&!q$sharing_authorized&&!q$scientific_admission)
check(identical(q$information_provenance_status,"not_derived_from_computational_ancestry"))
check(isTRUE(fn("sl_c15a_check")(q,raw(src),profile,"c15a","r1","CustomMetric")))
# Empty assignment set retains declaration graph and source checks.
z<-resolve(sub("[20, 50, 100]","[]",src,fixed=TRUE))
check(identical(z$analysis$graph,g)&&length(z$elaboration$scenarios)==0L)
# Explicit dependent factor adds a genuine value edge, not a new identity rule.
z<-resolve(sub("\u03c3 : \u211d\u208a = 2","\u03c3 : \u211d\u208a = n",src,fixed=TRUE))
check(path(S,N,"value") %in% names(z$analysis$graph$edges))
# A generator alias is a distinct pure local, with explicit stochastic uses.
z<-resolve(sub("X ~ Normal(\u03bc, \u03c3\u00b2) : n","v = \u03c3\u00b2\n        X ~ Normal(\u03bc, v) : n",src,fixed=TRUE))
V<-id(gk,"local","v")
check(path(V,GS,"value") %in% names(z$analysis$graph$edges))
check(path(X,V,"stochastic") %in% names(z$analysis$graph$edges))
# Inherited I3E cycle/stage checks remain authoritative.
cycle<-c(unname(g$edges),list(fn("sl_e_edge")(L,P,"value")))
err(fn("sl_e_analyze")(fn("sl_e_graph")(g$scope,unname(g$nodes),cycle)),"COMPUTATIONAL_CYCLE")
# N -> U also forms a cycle; test independent stage violation with two nodes.
gg<-fn("sl_e_graph")(g$scope,unname(g$nodes[c(N,U)]),list(fn("sl_e_edge")(N,U,"value")))
err(fn("sl_e_analyze")(gg),"STAGE_ORDER")
bad<-q;bad$analysis$order<-rev(bad$analysis$order)
err(fn("sl_c15a_check")(bad,raw(src),profile,"c15a","r1","CustomMetric"),"DEPENDENCY_REPLAY")
err(fn("sl_c15a_check")(q,raw(src),profile,"c15a","r2","CustomMetric"),"DEPENDENCY_REPLAY")
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.5A SCOPED NATIVE SCIENTIFIC DEPENDENCY PASS; %d focused assertions plus inherited C1 and W2E1; exact structural graph, computational ordering, nonordering identity/template links, conservative hoisting and replay; information authorization and execution pending\n",k))
