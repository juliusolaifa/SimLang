args <- commandArgs(TRUE)
expected <- file.path(args[[1L]],"qualification","a2-r1","reference-tables")
observed <- file.path(getwd(),"a2r1-evidence")
files <- c("POPULATION_COORDINATES.tsv","POPULATION_MATRICES.tsv","POPULATION_RISK.tsv",
    "JOINT_MC_REFERENCE_R4.tsv","PAIRED_MC_REFERENCE_R4.tsv")
checks <- 0L
for(file in files){
    x <- read.delim(file.path(expected,file),check.names=FALSE)
    y <- read.delim(file.path(observed,file),check.names=FALSE)
    if(!identical(dim(x),dim(y))||!identical(names(x),names(y)))stop("reference table layout: ",file)
    for(n in names(x)){
        a <- x[[n]]
        b <- y[[n]]
        checks <- checks+1L
        if(is.numeric(a)&&is.numeric(b)){
            if(!identical(is.na(a),is.na(b))||any(abs(a-b)>5e-12*pmax(1,abs(a)),na.rm=TRUE))
                stop("reference arithmetic: ",file," column ",n)
        }else if(!identical(a,b))stop("reference identity: ",file," column ",n)
    }
}
cat(sprintf("A2-R1 independent retained theoretical table parity PASS; %d column assertions\n",checks))
