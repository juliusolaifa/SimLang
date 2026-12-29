# Exact versions from C2.7 native PASS, run 52615149266 attempt 2.
# No fallback to a different package release or an untrusted source.
stopifnot(as.character(getRversion()) == "4.5.2")
pins <- c(digest="0.6.39", MASS="7.3-66")
mirrors <- c("https://cran.r-project.org", "https://cran.rstudio.com",
             "https://cloud.r-project.org", "https://cran.ma.imperial.ac.uk")
options(timeout=30)
tmp <- tempfile("simlang-deps-"); dir.create(tmp)
# Download exact source archives, then install locally. Check DESCRIPTION
# before installation; archive and installed implementation hashes retained.
sources <- list()
for (pkg in names(pins)) {
  version <- unname(pins[[pkg]])
  file <- paste0(pkg,"_",version,".tar.gz")
  dest <- file.path(tmp,file)
  success <- FALSE
  for (mirror in mirrors) {
    for (relative in c(paste0("src/contrib/",file),
                       paste0("src/contrib/Archive/",pkg,"/",file))) {
      url <- paste0(mirror,"/",relative)
      if (file.exists(dest)) unlink(dest)
      cat("PINNED DEPENDENCY DOWNLOAD:",url,"\n"); flush.console()
      ok <- tryCatch({
        status <- suppressWarnings(download.file(url,dest,mode="wb",method="libcurl",quiet=TRUE))
        identical(as.integer(status),0L) && file.exists(dest) && file.info(dest)$size > 0
      },error=function(e){cat(conditionMessage(e),"\n");FALSE})
      if (!ok) next
      meta <- tryCatch({
        desc <- file.path(pkg,"DESCRIPTION")
        scratch <- tempfile("metadata-",tmpdir=tmp);dir.create(scratch)
        untar(dest,files=desc,exdir=scratch)
        read.dcf(file.path(scratch,desc),fields=c("Package","Version"))
      },error=function(e)NULL)
      if (is.null(meta) || !identical(unname(meta[1,"Package"]),pkg) ||
          !identical(unname(meta[1,"Version"]),version)) next
      sources[[pkg]] <- list(file=dest,url=url,version=version)
      success <- TRUE;break
    }
    if (success) break
  }
  if (!success) stop("PINNED_DEPENDENCY_UNAVAILABLE: ",pkg," ",version)
  # install.packages may report a failure without throwing; verify the result.
  install.packages(dest,repos=NULL,type="source",quiet=FALSE)
  stopifnot(requireNamespace(pkg,quietly=TRUE),
            identical(as.character(packageVersion(pkg)),as.character(package_version(version))))
}
receipt <- data.frame(package=names(pins),version=unname(pins),
  url=vapply(sources,function(x)x$url,character(1)),
  source_sha256=vapply(sources,function(x)digest::digest(file=x$file,algo="sha256",serialize=FALSE),character(1)),
  stringsAsFactors=FALSE)
# Installed file hashes bind the specific runtime, not just version labels.
for (pkg in names(pins)) {
  root <- system.file(package=pkg)
  paths <- sort(list.files(root,recursive=TRUE,full.names=TRUE,all.files=TRUE),method="radix")
  paths <- paths[!file.info(paths)$isdir]
  hashes <- vapply(paths,function(p)digest::digest(file=p,algo="sha256",serialize=FALSE),character(1))
  receipt$installed_sha256[match(pkg,receipt$package)] <- digest::digest(
    paste(substring(paths,nchar(root)+2L),hashes,collapse="\n"),algo="sha256",serialize=FALSE)
}
print(receipt,row.names=FALSE);print(sessionInfo())
out <- Sys.getenv("RUNNER_TEMP",unset=tempdir())
write.table(receipt,file.path(out,"simlang-dependencies.tsv"),sep="\t",row.names=FALSE,quote=FALSE)
cat("PINNED DEPENDENCIES PASS\n")
