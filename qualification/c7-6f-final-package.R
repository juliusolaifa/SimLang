args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);lib<-normalizePath(args[2])
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('C7.6F assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
seed<-function()if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv)else NULL
# Unrelated empty working directory, prior RNG state intentionally present.
oldwd<-getwd();where<-tempfile('simlang-final-');dir.create(where);setwd(where)
set.seed(792L);prior<-seed();kind<-RNGkind()
library(SimLang,lib.loc=lib)
check(identical(as.character(packageVersion('SimLang',lib.loc=lib)),'0.0.0.9196'))
check(identical(seed(),prior)&&identical(RNGkind(),kind))
ns<-asNamespace('SimLang');fn<-function(n)get(n,ns,inherits=FALSE)
expected<-c('sl_read','sl_parse_source','sl_compile','sl_6d_start','sl_6d_pending','sl_6d_run','sl_6d_save','sl_6d_restore','sl_6d_result','sl_6e_report','sl_6e_export','sl_6e_verify_export','sl_capabilities','sl_validate','sl_bind_requests','sl_execute','sl_report','sl_extend','sl_snapshot','sl_inspect_report','sl_export_report')
check(setequal(getNamespaceExports('SimLang'),expected))
for(n in expected)check(is.function(fn(n))&&identical(environment(fn(n)),ns))
m<-fn('sl_installed_manifest')()
check(length(readLines(m))==168L)
check(identical(digest::digest(file=m,algo='sha256',serialize=FALSE),'95f66a430d71ab7922c9e737c00dba51d90494cba680c6b1286ab8cdb59cb353'))
profile<-fn('sl_installed_profile')()
caps<-sl_capabilities()
check(length(caps$validation)==13L&&!caps$dispatch_authorized)
check(all(vapply(caps$validation,function(x)!x$scientific_admission,logical(1))))
check(identical(caps$validation$sequential_precision$execution_scope,'explicit_ordered_batches_or_one_registered_next_look'))
check(identical(caps$validation$retained_origin$execution_scope,'ordered_periodic_full_result_retention'))
check(identical(caps$software_manifest_sha256,digest::digest(file=m,algo='sha256',serialize=FALSE)))
check(length(list.files(where,all.files=TRUE,no..=TRUE))==0L)
# Prove that each escape-only edit reconstructs the exact predecessor
# bytes and parses to identical R expressions. No scientific code changes.
prior_source_sha256<-c(
    'SimLang/R/w2d-composition.R'='d44c7b0eecd10e326d73c773752cbc56d6fe704aa034654bce12b73f5e6c8b03',
    'SimLang/R/w2f-contracts.R'='f0f938bc663b3c7b54a935b620ce4d8983443f0fbabb55f617b5e84315131898',
    'SimLang/R/w3d-contracts.R'='d562d69c9ed6b44ab8b49fec08f08094107381d110f5c1ed3d6a7c6a27ac5fa5',
    'SimLang/R/w4c-contracts.R'='1622794a3d1a2d0a0eaa071e739980c603c3bdda70e9746a7553e934890c9fb9',
    'SimLang/R/w5b-contracts.R'='5191d6de502500ba1028bb02fb96e262c97dfd4c2ce76ee26e1b4ae0430f11de')
for(p in names(prior_source_sha256)){
    path<-file.path(dirname(root),p)
    bytes<-readBin(path,'raw',n=file.info(path)$size)
    txt<-rawToChar(bytes)
    check(all(as.integer(bytes)<128L))
    esc<-if(grepl('w4c-contracts.R',p,fixed=TRUE)) '\\u2264' else '\\u00d7'
    char<-if(grepl('w4c-contracts.R',p,fixed=TRUE)) '\u2264' else '\u00d7'
    restored<-sub(esc,char,txt,fixed=TRUE)
    check(identical(digest::digest(charToRaw(enc2utf8(restored)),algo='sha256',serialize=FALSE),unname(prior_source_sha256[[p]])))
    check(identical(parse(text=txt,keep.source=FALSE),parse(text=restored,keep.source=FALSE)))
}
check(identical(get('pchisq',envir=ns,inherits=TRUE),stats::pchisq))
check(identical(seed(),prior)&&identical(RNGkind(),kind))

# Modify only disposable installed copies. Always restore exact resource.
tamper<-function(path,call,missing_msg,bad_msg){
    bytes<-readBin(path,'raw',n=file.info(path)$size)
    on.exit(writeBin(bytes,path),add=TRUE)
    unlink(path);check(!file.exists(path))
    z<-tryCatch(call(),error=identity)
    check(inherits(z,'error')&&grepl(missing_msg,conditionMessage(z),fixed=TRUE))
    writeBin(c(bytes,as.raw(0x20)),path)
    z<-tryCatch(call(),error=identity)
    check(inherits(z,'error')&&grepl(bad_msg,conditionMessage(z),fixed=TRUE))
    writeBin(bytes,path)
    check(identical(readBin(path,'raw',n=file.info(path)$size),bytes))
}
tamper(fn('sl_installed_resource')('unicode','compose.tsv'),fn('sl_installed_profile'),
       'required installed resource unavailable','Unicode resource integrity failure')
tamper(m,fn('sl_installed_manifest'),'required installed resource unavailable','software manifest integrity failure')
check(identical(fn('sl_installed_profile')(),profile))
check(identical(sl_capabilities(),caps))
check(identical(seed(),prior)&&identical(RNGkind(),kind))
check(length(list.files(where,all.files=TRUE,no..=TRUE))==0L)
setwd(oldwd);unlink(where,recursive=TRUE)
cat(sprintf('C7.6F SCOPED NATIVE FINAL PACKAGE PASS; %d focused assertions; exact namespace, resource tampering, ambient RNG and directory isolation; separate R CMD check required\n',k))
