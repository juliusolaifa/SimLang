# AST-to-registry syntax inventory. Explicitly NOT a closed scientific IR.
# No expression resolution, dataflow, scientific type admission or execution.
sl_ast_payload <- function(x) {
  if (!is.list(x)) return(x)
  if (!is.null(names(x)) && !is.null(x$tag)) x$span <- NULL
  lapply(x,sl_ast_payload)
}
sl_i3a_index <- function(ast,namespace,revision) {
  namespace <- sl_i3_id(namespace); revision <- sl_i3_id(revision)
  if (!identical(ast$schema,"SimLang-AST-v0.1") || !identical(ast$mode,"module") || !identical(ast$tree$tag,"module")) sl_i3_fail("AST_SCHEMA","expected I2 module AST")
  r <- sl_registry(namespace); aliases <- list(); roots <- list(); requests <- list()
  module_scope <- sl_i3_path(namespace,"module")
  decls <- ast$tree$declarations
  kind_of <- c(study_declaration="study",design_declaration="design",design_declaration_reference="design",generate_declaration="generator",method_declaration="method",metric_declaration="metric")
  # Pass 1: reserve explicit module-level names, including forward references.
  for (d in decls) {
    if (d$tag %in% c("execute_declaration","report_declaration")) next
    if (!d$tag %in% names(kind_of)) sl_i3_fail("UNSUPPORTED_AST","unknown module declaration")
    k <- sl_key(unname(kind_of[d$tag]),sl_i3_path(namespace,"module",d$name),revision)
    aliases <- sl_alias_add(aliases,sl_alias(module_scope,d$name,k))
  }
  # Scope lookup before all records exist; closure checked below. Only simple
  # direct name/call references are bound here. General design algebra deferred.
  find_alias <- function(kind,name) {
    a <- sl_alias(module_scope,name,sl_key(kind,"placeholder","0"))
    j <- which(vapply(aliases,sl_alias_token,character(1))==sl_alias_token(a))
    if (length(j)!=1L) sl_i3_fail("UNRESOLVED_NAME",paste("unresolved module reference",kind,name))
    aliases[[j]]$key
  }
  template_edges <- function(kind,expr) {
    if (identical(expr$tag,"name")) return(list(sl_edge("template",find_alias(kind,expr$name))))
    if (identical(expr$tag,"call") && identical(expr$callee$tag,"name")) {
      n <- expr$callee$name
      # Design algebra calls are not simple template instances.
      if (kind=="design") return(list())
      return(list(sl_edge("template",find_alias(kind,n))))
    }
    list()
  }
  put <- function(k,d,edges=list()) {r <<- sl_reg_add(r,sl_record(k,sl_ast_payload(d),edges)); k}
  for (d in decls) {
    if (d$tag %in% c("execute_declaration","report_declaration")) {
      # Standalone requests may reference a study in another source module.
      # Preserve unresolved requests rather than pretending they are executable.
      a <- sl_alias(module_scope,d$name,sl_key("study","placeholder","0"))
      j <- which(vapply(aliases,sl_alias_token,character(1))==sl_alias_token(a))
      requests[[length(requests)+1L]] <- list(syntax=sl_i3_canonical(sl_ast_payload(d)),study=if(length(j)==1L) aliases[[j]]$key else NULL)
      next
    }
    kind <- unname(kind_of[d$tag]); k <- find_alias(kind,d$name)
    if (kind!="study") {
      edges <- if(d$tag=="design_declaration_reference") template_edges("design",d$expression) else list()
      put(k,d,edges); next
    }
    roles <- setNames(rep(list(list()),7L),c("aim","design","generator","target","method","evaluation","replication"))
    auxiliary <- list(); scope <- sl_i3_path(namespace,"study",d$name)
    add_child <- function(kind,name,node,edges=list(),named=TRUE) {
      key <- sl_key(kind,sl_i3_path(scope,kind,name),revision)
      if (named) aliases <<- sl_alias_add(aliases,sl_alias(scope,name,key))
      put(key,node,edges)
      if (kind=="operation") auxiliary[[length(auxiliary)+1L]] <<- key
      else roles[[kind]][[length(roles[[kind]])+1L]] <<- key
      invisible(key)
    }
    for (b in d$body) {
      tag <- b$tag
      if (tag %in% c("design","design_reference","generate","generate_reference","replication")) {
        ckind <- if (startsWith(tag,"design")) "design" else if (startsWith(tag,"generate")) "generator" else "replication"
        e <- if (endsWith(tag,"_reference")) template_edges(ckind,b$expression) else list()
        add_child(ckind,"component",b,e,FALSE)
      } else if (tag %in% c("aims","targets","evaluate")) {
        ckind <- switch(tag,aims="aim",targets="target",evaluate="evaluation")
        for (i in seq_along(b$body)) {
          x <- b$body[[i]]; named <- !is.null(x$name)
          # Separate tagged name and ordinal namespaces; no synthetic name collision.
          label <- if(named) sl_i3_path("name",x$name) else sl_i3_path("ordinal",as.character(i))
          child <- add_child(ckind,label,x,list(),FALSE)
          if(named) aliases <- sl_alias_add(aliases,sl_alias(scope,x$name,child))
        }
      } else if (tag %in% c("inline_method","method_reference","methods","operation")) {
        xs <- if (tag=="methods") b$body else list(b)
        for (x in xs) {
          ckind <- if(x$tag=="operation") "operation" else "method"
          e <- if(x$tag=="method_reference") template_edges("method",x$expression) else list()
          add_child(ckind,x$name,x,e)
        }
      } else sl_i3_fail("UNSUPPORTED_AST","unrecognized study component")
    }
    # Structural membership only; ordered role lists preserved conservatively.
    refs <- c(unlist(roles,recursive=FALSE,use.names=FALSE),auxiliary)
    put(k,d,lapply(refs,function(x) sl_edge("descriptive",x)))
    roots[[length(roots)+1L]] <- list(study=k,roles=roles,auxiliary=auxiliary)
  }
  sl_reg_check(r)
  list(schema="SimLang-I3A-index-v0.1",status="unelaborated",runnable=FALSE,
       registry=r,authoring_aliases=aliases,roots=roots,requests=requests,
       pending=as.list(c("mathematical_types","operation_contracts","scientific_roles","information_authorization","data_dependencies","default_expansion","scientific_admission")))
}
