args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2])
for(f in c("c5-7-verify_native.R","c5-8-verify_native.R")){
  stopifnot(identical(system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(file.path(root,f)),shQuote(root),shQuote(lib))),0L))
}
cat("C5-EXTENSION INTEGRATED NATIVE MATRIX PASS; exact archived focused suites\n")
