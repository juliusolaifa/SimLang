# I3A: finite, value-semantic registry. Not a security boundary or executor.
sl_i3_fail <- function(code, message) {
  stop(structure(list(message=message, call=NULL, code=code),
                 class=c("simlang_registry_error","error","condition")))
}
sl_i3_text <- function(x) {
  if (!is.character(x) || length(x)!=1L || is.na(x) ||
      !is.null(attributes(x)) || Encoding(x)=="bytes" || !validUTF8(enc2utf8(x)))
    sl_i3_fail("TEXT", "expected a scalar UTF-8 string")
  enc2utf8(x)
}
sl_i3_id <- function(x) {
  x <- sl_i3_text(x)
  if (!nzchar(x)) sl_i3_fail("IDENTITY", "empty identity component")
  x
}
# Restricted portable tree: named lists are maps, unnamed lists are sequences.
# Integers are exact int32 metadata. Mathematical numerals remain AST strings.
# No host closures, environments, foreign pointers, floating values, NA or classes.
sl_i3_canonical <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.list(x)) {
    a <- attributes(x)
    if (!is.null(a) && !identical(names(a),"names"))
      sl_i3_fail("PORTABLE", "list attributes outside portable profile")
    n <- names(x)
    if (is.null(n)) return(lapply(x,sl_i3_canonical))
    n <- vapply(n,sl_i3_id,character(1),USE.NAMES=FALSE)
    if (anyDuplicated(n)) sl_i3_fail("DUPLICATE_FIELD", "duplicate map field")
    i <- order(n,method="radix")
    return(setNames(lapply(unname(x)[i],sl_i3_canonical),n[i]))
  }
  if (is.character(x)) return(sl_i3_text(x))
  if ((is.integer(x) || is.logical(x)) && length(x)==1L && !is.na(x) && is.null(attributes(x))) return(x)
  sl_i3_fail("PORTABLE", "value outside restricted portable profile")
}
sl_i3_fields <- function(x, fields) {
  if (!is.list(x) || length(x)!=length(fields) || !setequal(names(x),fields) || anyDuplicated(names(x)))
    sl_i3_fail("SCHEMA", "unexpected or missing record fields")
  invisible(TRUE)
}
sl_i3_kinds <- c("study","aim","design","generator","target","method","evaluation","replication","operation","external","metric")
sl_key <- function(kind,id,revision) {
  kind <- sl_i3_id(kind); id <- sl_i3_id(id); revision <- sl_i3_id(revision)
  if (!kind %in% sl_i3_kinds) sl_i3_fail("KIND", "unknown declaration kind")
  if (revision %in% c("latest","current","*")) sl_i3_fail("REVISION", "mutable revision alias is not an exact revision")
  list(kind=kind,id=id,revision=revision)
}
sl_key_check <- function(k) {
  sl_i3_fields(k,c("kind","id","revision")); sl_key(k$kind,k$id,k$revision)
}
# Length prefixes refer to bytes, not characters; no delimiter collision.
sl_i3_path <- function(...) {
  p <- lapply(list(...),sl_i3_id)
  paste0(vapply(p,function(s) paste0(nchar(s,type="bytes"),":",s),character(1)),collapse="")
}
sl_key_token <- function(k) { k <- sl_key_check(k); sl_i3_path(k$kind,k$id,k$revision) }
sl_edge <- function(relation,key) {
  relation <- sl_i3_id(relation)
  if (!relation %in% c("data","descriptive","policy","template")) sl_i3_fail("EDGE", "unknown relation")
  list(relation=relation,key=sl_key_check(key))
}
sl_record <- function(key,payload,dependencies=list()) {
  key <- sl_key_check(key)
  if (!is.list(dependencies) || !is.null(names(dependencies))) sl_i3_fail("EDGE", "dependencies must be a sequence")
  deps <- lapply(dependencies,function(e) {sl_i3_fields(e,c("relation","key")); sl_edge(e$relation,e$key)})
  tokens <- vapply(deps,function(e) sl_i3_path(e$relation,sl_key_token(e$key)),character(1))
  if (anyDuplicated(tokens)) sl_i3_fail("DUPLICATE_EDGE", "duplicate dependency edge")
  list(key=key,payload=sl_i3_canonical(payload),dependencies=deps[order(tokens,method="radix")])
}
sl_registry <- function(lineage) list(schema="SimLang-registry-I3A-v0.1",lineage=sl_i3_id(lineage),records=list())
sl_reg_header <- function(r) {
  sl_i3_fields(r,c("schema","lineage","records"));
  if (!identical(r$schema,"SimLang-registry-I3A-v0.1") || !is.list(r$records) || !is.null(names(r$records))) sl_i3_fail("SCHEMA","registry schema")
  sl_i3_id(r$lineage); invisible(TRUE)
}
sl_reg_tokens <- function(r) vapply(r$records,function(x) sl_key_token(x$key),character(1))
sl_reg_add <- function(r,record) {
  sl_reg_header(r); sl_i3_fields(record,c("key","payload","dependencies"))
  record <- sl_record(record$key,record$payload,record$dependencies)
  tokens <- sl_reg_tokens(r); k <- sl_key_token(record$key); j <- match(k,tokens)
  if (!is.na(j)) {
    if (!identical(r$records[[j]],record)) sl_i3_fail("REVISION_CONFLICT", "changed declaration under immutable key")
    return(r)
  }
  r$records <- c(r$records,list(record)); r$records <- r$records[order(c(tokens,k),method="radix")]; r
}
sl_reg_get <- function(r,key,expected_kind=NULL) {
  sl_reg_header(r); key <- sl_key_check(key)
  if (!is.null(expected_kind) && !identical(key$kind,sl_i3_id(expected_kind))) sl_i3_fail("KIND_MISMATCH","incompatible reference kind")
  j <- which(sl_key_token(key)==sl_reg_tokens(r))
  if (!length(j)) sl_i3_fail("UNRESOLVED_KEY","exact reference not in registry")
  if (length(j)!=1L) sl_i3_fail("DUPLICATE_KEY","ambiguous exact key in snapshot")
  r$records[[j]]
}
sl_reg_check <- function(r,closed=TRUE) {
  sl_reg_header(r)
  if (!is.logical(closed) || length(closed)!=1L || is.na(closed)) sl_i3_fail("SCHEMA","closed flag")
  tokens <- sl_reg_tokens(r)
  if (anyDuplicated(tokens)) sl_i3_fail("DUPLICATE_KEY","duplicate exact key in snapshot")
  rebuilt <- sl_registry(r$lineage)
  for (d in r$records) rebuilt <- sl_reg_add(rebuilt,d)
  if (!identical(rebuilt,r)) sl_i3_fail("NONCANONICAL","registry not canonical")
  if (closed) for (d in r$records) for (e in d$dependencies) sl_reg_get(r,e$key)
  invisible(TRUE)
}
# Authoring aliases are explicitly scoped, kind-specific and external to the registry.
sl_alias <- function(scope,name,key) list(scope=sl_i3_id(scope),name=sl_i3_id(name),key=sl_key_check(key))
sl_alias_token <- function(a) sl_i3_path(a$scope,a$key$kind,a$name)
sl_alias_add <- function(aliases,a) {
  sl_i3_fields(a,c("scope","name","key")); a <- sl_alias(a$scope,a$name,a$key)
  tok <- vapply(aliases,sl_alias_token,character(1)); k <- sl_alias_token(a)
  if (k %in% tok) sl_i3_fail("DUPLICATE_NAME","duplicate authoring binding within kind and scope")
  c(aliases,list(a))[order(c(tok,k),method="radix")]
}
sl_resolve <- function(r,aliases,scope,kind,name) {
  a <- sl_alias(scope,name,sl_key(kind,"resolution-placeholder","0")); k <- sl_alias_token(a)
  tok <- vapply(aliases,sl_alias_token,character(1)); j <- which(tok==k)
  if (length(j)!=1L) sl_i3_fail(if(length(j)) "AMBIGUOUS_NAME" else "UNRESOLVED_NAME", "no unique explicit authoring binding")
  sl_reg_get(r,aliases[[j]]$key,kind)$key
}
# Nominal target instance only. Typed context and scope authorization belong to I3D.
sl_target_identity <- function(r,key,context,scope) {
  key <- sl_reg_get(r,key,"target")$key
  list(lineage=r$lineage,key=key,context=sl_i3_canonical(context),scope=sl_i3_canonical(scope))
}
sl_target_same <- function(a,b) identical(a,b)

# Extension is checked against an explicitly supplied retained baseline. A new
# standalone snapshot cannot certify its own historical immutability.
sl_reg_extend <- function(base, proposed) {
  sl_reg_check(base); sl_reg_check(proposed,closed=FALSE)
  if (!identical(base$lineage,proposed$lineage)) sl_i3_fail("LINEAGE","registry lineage mismatch")
  result <- base
  for (d in proposed$records) result <- sl_reg_add(result,d)
  sl_reg_check(result); result
}
