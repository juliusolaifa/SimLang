args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2]);library(SimLang,lib.loc=lib)
fn<-function(n)get(n,asNamespace("SimLang"));profile<-fn("sl_installed_profile")()
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf("C1.3F2 assertion %d failed: %s",k+1L,paste(deparse(substitute(ok)),collapse=" ")),call.=FALSE);k<<-k+1L}
seed<-function()if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv)else NULL
before<-seed();kind0<-RNGkind()
status<-system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,"c1-3f1-verify_native.R")),shQuote(root),shQuote(lib)))
check(identical(status,0L))
raw<-function(s)charToRaw(enc2utf8(s))
mu<-intToUtf8(956L);sigma<-intToUtf8(963L);beta<-intToUtf8(946L)
# Independent reference axes, with exact decimal components specified
# explicitly. No use of interpreter token construction or normalization.
dec<-list("0"=c("0","0","0"),"1"=c("1","1","0"),"2"=c("1","2","0"),
          "20"=c("1","2","1"),"50"=c("1","5","1"),"100"=c("1","1","2"),
          "0.2"=c("1","2","-1"),"0.5"=c("1","5","-1"))
axis<-function(domain,values)list(domain=domain,values=as.character(values))
normal<-function(n=c(20,50,100),m=c(0,1))setNames(list(axis("PositiveInteger",n),axis("Real",m),axis("PositiveReal",2)),c("n",mu,sigma))
references<-list(
 NormalMean=normal(),
 RegressionComparison=setNames(list(axis("PositiveInteger",c(50,100)),axis("Real",c(0,0.5,1)),axis("Distribution",c("Normal","StudentT3"))),c("n",beta,"D")),
 MeanTests=setNames(list(axis("PositiveInteger",c(20,100)),axis("Real",c(0,0.2,0.5))),c("n",mu)),
 SupportRecovery=list(n=axis("PositiveInteger",c(50,100)),p=axis("PositiveInteger",c(20,100))),
 FuturePrediction=normal(),BootstrapMean=normal(),QuadraticOptimization=normal(),
 FailureAware=normal(),PrecisionStudy=normal(),ExtensionBase=normal(c(20,50),0),
 ExtensionNext=normal(c(20,50,100),0),ComposedMean=normal(),CustomMetric=normal())
counts<-c(6L,12L,6L,4L,6L,6L,6L,6L,6L,2L,3L,6L,6L)
public<-setNames(rep(list(list("n")),length(references)),names(references))
public$RegressionComparison<-list();public$SupportRecovery<-list("n","p")
encode<-function(parts)paste0(vapply(parts,function(x)paste0(nchar(enc2utf8(x),type="bytes"),":",x),character(1)),collapse="")
key<-function(values,axes){
    parts<-"scenario"
    for(n in sort(names(axes),method="radix")){
        d<-axes[[n]]$domain;v<-values[[n]]
        parts<-c(parts,n,d,if(d=="Distribution")v else dec[[v]])
    }
    encode(parts)
}
z<-sl_read(file.path(root,"c1-1","book-13-source.qmd"))
ll<-strsplit(rawToChar(z),"\n",fixed=TRUE)[[1L]]
fence<-strrep(intToUtf8(96L),3L);beg<-which(ll==paste0(fence,"simlang"))
blocks<-lapply(beg,function(i){j<-which(seq_along(ll)>i&ll==fence)[1L];paste(ll[seq.int(i+1L,j-1L)],collapse="\n")})
total<-0L
for(i in seq_along(references)){
    study<-names(references)[i];axes<-references[[study]]
    hits<-Filter(function(s)grepl(paste0("(?m)^study ",study," \\{"),s,perl=TRUE),blocks)
    check(length(hits)==1L)
    src<-raw(hits[[1L]])
    q<-fn("sl_c13f_resolve")(src,profile,"c13f2","r1",study,"inline",256L)
    grid<-expand.grid(lapply(axes,function(x)x$values),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
    expected<-vapply(seq_len(nrow(grid)),function(j)key(as.list(grid[j,,drop=FALSE]),axes),character(1))
    check(nrow(grid)==counts[i]&&length(q$assignments)==counts[i])
    check(identical(names(q$assignments),sort(expected,method="radix")))
    check(identical(names(q$types),sort(names(axes),method="radix")))
    check(all(vapply(names(axes),function(n)identical(q$types[[n]]$domain,axes[[n]]$domain),logical(1))))
    check(identical(q$public_requested,public[[study]]))
    check(identical(q$owner,q$declaration$roots[[1L]]$B$D[[1L]]))
    check(identical(q$declaration$source_sha256,digest::digest(src,algo="sha256",serialize=FALSE)))
    check(!q$scientific_ir&&!q$scientific_admission&&!q$runnable&&!q$dispatch_authorized&&!q$authorization_granted)
    check(isTRUE(fn("sl_c13f_check")(q,src,profile,"c13f2","r1",study,"inline",256L)))
    # Compare every coordinate payload against the independent grid,
    # not only the interpreter-generated assignment identifier.
    for(j in seq_len(nrow(grid))){
        r<-q$assignments[[expected[j]]]
        for(n in names(axes)){
            v<-grid[[n]][j]
            if(axes[[n]]$domain=="Distribution"){
                check(identical(r[[n]]$kind,v)&&identical(r[[n]]$sampling_authorized,FALSE))
            }else{
                d<-r[[n]]$exact
                check(identical(c(as.character(d$sign),d$digits,as.character(d$exponent)),dec[[v]]))
            }
        }
    }
    if(study=="SupportRecovery"){
        check(sum(vapply(q$assignments,function(r)as.numeric(r$p$literal)>=as.numeric(r$n$literal),logical(1)))==2L)
    }
    total<-total+length(q$assignments)
    cat(sprintf("C1.3F2 DESIGN REFERENCE PASS: %s; %d assignments\n",study,length(q$assignments)))
}
check(total==75L)
check(identical(before,seed())&&identical(kind0,RNGkind()))
cat(sprintf("C1.3F2 SCOPED NATIVE INTEGRATED FINITE DESIGN PASS; %d focused assertions plus inherited C1.3F1/E/D/C/B/A C1.2 C1.1; 13 original designs, 75 independently specified assignments, exact types, keys, payloads and public requests; LC46 remains open; no authorization or execution\n",k))
