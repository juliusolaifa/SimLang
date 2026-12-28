# SimLang I2: syntax only. Input is the frozen I1 token data frame.
# No source execution, host-language evaluation, or registry lookup.
sl_parse_tokens <- function(tokens, mode=c("module","expression"), max_depth=100L) {
  mode <- match.arg(mode)
  stopifnot(is.data.frame(tokens), identical(names(tokens),c("kind","value","raw","byte_start","byte_end","line","column")), nrow(tokens)>0L,
            identical(tail(tokens$kind,1L),"EOF"), sum(tokens$kind=="EOF")==1L,
            length(max_depth)==1L, is.finite(max_depth), max_depth>=1L)
  # Drop logical newlines inside parentheses/brackets only. Keep spans from I1.
  keep <- rep(TRUE,nrow(tokens)); stack <- character()
  for(j in seq_len(nrow(tokens))) {
    k <- tokens$kind[j]; v <- tokens$value[j]
    if(k=="NEWLINE" && length(stack)) keep[j] <- FALSE
    if(k=="OP") {
      if(v %in% c("(","[")) stack <- c(stack,if(v=="(") ")" else "]")
      if(length(stack) && v==tail(stack,1L)) stack <- head(stack,-1L)
    }
  }
  t <- tokens[keep,,drop=FALSE]; i <- 1L; depth <- 0L; report_mode <- FALSE
  kind <- function(offset=0L) t$kind[min(i+offset,nrow(t))]
  value <- function(offset=0L) t$value[min(i+offset,nrow(t))]
  at <- function(k,v=NULL,offset=0L) kind(offset)==k && (is.null(v) || value(offset)==v)
  op <- function(v,offset=0L) at("OP",v,offset)
  kw <- function(v,offset=0L) at("KEYWORD",v,offset)
  ctx <- function(v,offset=0L) at("NAME",v,offset)
  fail <- function(code,msg,j=i) {
    j <- min(j,nrow(t)); z <- t[j,]
    stop(structure(list(message=sprintf("%s at %d:%d (byte %d)",msg,z$line,z$column,z$byte_start),call=NULL,
      code=code,byte_start=z$byte_start,byte_end=z$byte_end,line=z$line,column=z$column,
      actual_kind=z$kind,actual_value=z$value),class=c("simlang_parse_error","error","condition")))
  }
  pop <- function() {if(at("EOF")) fail("UNEXPECTED_EOF","unexpected end of source"); j <- i; i <<- i+1L; j}
  expect <- function(k,v=NULL) {if(!at(k,v)) fail("EXPECTED_TOKEN",paste("expected",k,if(is.null(v)) "" else v)); pop()}
  take <- function(k,v=NULL) {if(at(k,v)) {pop(); TRUE} else FALSE}
  skip_nl <- function() {while(at("NEWLINE")) pop(); invisible(NULL)}
  span <- function(a,b=i-1L) list(byte_start=t$byte_start[a],byte_end=t$byte_end[max(a,b)],line=t$line[a],column=t$column[a])
  node <- function(tag,a,...) {force(a); fields <- list(...); c(list(tag=tag,span=span(a)),fields)}
  name <- function() t$value[expect("NAME")]
  terminal <- function() if(kind() %in% c("OP","KEYWORD")) value() else ""
  guard <- function() {depth <<- depth+1L; if(depth>max_depth) fail("DEPTH_LIMIT","parser nesting budget exceeded")}
  leave <- function() {depth <<- depth-1L}
  # Expressions. Group nodes preserve explicit power-chain boundaries.
  expr <- function() {guard(); on.exit(leave()); disjunction()}
  tier <- function(next_fn,ops) {
    a <- i; x <- next_fn()
    while(terminal() %in% ops) {v <- value(); pop(); y <- next_fn(); x <- node("binary",a,operator=v,left=x,right=y)}
    x
  }
  disjunction <- function() tier(conjunction,"or")
  conjunction <- function() tier(negation,"and")
  negation <- function() {guard(); on.exit(leave()); a <- i; if(take("KEYWORD","not")) node("unary",a,operator="not",operand=negation()) else comparison()}
  comparison <- function() {
    a <- i; x <- union_expr(); v <- terminal()
    if(kw("not") && kw("in",1L)) {pop();pop();v <- "not in"} else if(v %in% c("==","!=","<","<=",">",">=","in","not in")) {pop()} else return(x)
    y <- union_expr(); node("binary",a,operator=v,left=x,right=y)
  }
  union_expr <- function() tier(intersection,"union_infix")
  intersection <- function() tier(addition,"intersect_infix")
  addition <- function() tier(multiplication,c("+","-"))
  multiplication <- function() tier(unary,c("*","/","@"))
  unary <- function(caret=FALSE) {
    guard(); on.exit(leave()); a <- i
    if(op("+") || op("-")) {v <- value();pop();return(node("unary",a,operator=v,operand=unary(caret)))}
    power(caret)
  }
  power <- function(caret) {
    a <- i; x <- postfix()
    if(at("SUP_POWER")) {
      if(caret) fail("MIXED_POWER","group mixed exponent notation")
      if(t$byte_end[i-1L]!=t$byte_start[i]) fail("DETACHED_SUPERSCRIPT","superscript must attach")
      v <- value(); pop()
      if(op("^") || at("SUP_POWER")) fail("MIXED_POWER","group mixed exponent notation")
      return(node("superscript_power",a,base=x,exponent=v))
    }
    if(take("OP","^")) {y <- unary(TRUE);return(node("binary",a,operator="^",left=x,right=y))}
    x
  }
  direct <- function(x) {while(x$tag=="group") x <- x$expression; x$tag %in% c("name","domain","qualified","math_callable")}
  postfix <- function() {
    a <- i; x <- primary()
    repeat {
      if(take("OP","(")) {
        if(!direct(x)) fail("INDIRECT_CALL","only direct calls are admitted",a)
        args <- list(); seen <- character()
        if(!op(")")) repeat {
          start <- i; n <- NULL
          if(at("NAME") && op("=",1L)) {
            n <- name();pop(); if(n %in% seen) fail("DUPLICATE_ARGUMENT","duplicate named argument",start); seen <- c(seen,n)
          } else if(length(seen)) fail("ARGUMENT_ORDER","positional argument follows named argument")
          arg <- expr(); args[[length(args)+1L]] <- node("argument",start,name=n,expression=arg)
          if(!take("OP",",")) break
        }
        expect("OP",")"); x <- node("call",a,callee=x,arguments=args)
      } else if(take("OP","[")) {
        ix <- list()
        repeat {start <- i; ix[[length(ix)+1L]] <- if(take("OP",":")) node("all",start) else expr(); if(!take("OP",",")) break}
        expect("OP","]"); x <- node("index",a,object=x,selectors=ix)
      } else if(take("OP",".")) {n <- name();x <- node("field",a,object=x,name=n)} else break
    }
    x
  }
  primary <- function() {
    a <- i; k <- kind(); v <- value()
    if(k %in% c("NUMBER","STRING","DOMAIN","INFINITY")) {pop();return(node(tolower(k),a,value=v))}
    if(k=="KEYWORD" && v %in% c("true","false")) {pop();return(node("boolean",a,value=v=="true"))}
    if(kw("targets") && op(".",1L)) {pop();pop(); n <- name();return(node("target_identity",a,name=n))}
    if(report_mode && kw("method")) {pop();return(node("report_axis",a,name=v))}
    if(k=="NAME" || k=="MATH_CALL") {
      pop()
      if(k=="NAME" && take("OP","::")) {n <- name();return(node("qualified",a,namespace=v,name=n))}
      aliases <- setNames(c("expectation","probability"),c("\U0001d53c","\U0001d547"))
      if(k=="MATH_CALL" || v %in% names(aliases)) {
        if(!op("(")) fail("MATH_CALL_REQUIRED","mathematical callable requires arguments",a)
        if(v %in% names(aliases)) v <- unname(aliases[v])
        return(node("math_callable",a,name=v))
      }
      return(node("name",a,name=v))
    }
    if(take("OP","(")) {x <- expr();expect("OP",")");return(node("group",a,expression=x))}
    if(take("OP","[")) {
      xs <- list(); if(!op("]")) repeat {xs[[length(xs)+1L]] <- expr();if(!take("OP",",")) break}
      expect("OP","]");return(node("sequence",a,items=xs))
    }
    fail("EXPECTED_EXPRESSION","expected expression")
  }
  # Declaration grammar. Context words are NAME tokens; quoted words never match.
  block <- function(stmt) {
    expect("OP","{"); skip_nl(); xs <- list()
    while(!op("}")) {
      xs[[length(xs)+1L]] <- stmt()
      if(!op("}")) {expect("NEWLINE");skip_nl()}
    }
    expect("OP","}");xs
  }
  rhs <- function() {expect("OP","=");skip_nl();expr()}
  binding <- function(tag="binding",required_type=FALSE,a=i) {
    force(a); n <- name(); typ <- NULL
    if(take("OP",":")) typ <- expr() else if(required_type) fail("TYPE_REQUIRED","type annotation required")
    x <- rhs();node(tag,a,name=n,type=typ,expression=x)
  }
  slot <- function(tag) {a <- i;expect("NAME",tag);n <- name();expect("OP",":");typ <- expr();node(paste0(tag,"_slot"),a,name=n,type=typ)}
  names_list <- function() {xs <- name();while(take("OP",",")) xs <- c(xs,name());as.list(xs)}
  directive <- function(v) {a <- i;expect("NAME",v);expect("OP","(");ns <- names_list();expect("OP",")");node(v,a,names=ns)}
  design_stmt <- function() {
    a <- i; if(take("KEYWORD","where")) {x <- expr();return(node("where",a,expression=x))}
    if(ctx("public") && op("(",1L)) return(directive("public"))
    binding()
  }
  generator_stmt <- function(template=FALSE) {
    a <- i; if(template && ctx("input") && at("NAME",offset=1L)) return(slot("input"))
    if(ctx("observe") && op("(",1L)) return(directive("observe"))
    if(at("NAME") && (op("~",1L) || op("|",1L))) {
      n <- name(); parents <- NULL; count <- NULL
      if(take("OP","|")) parents <- names_list()
      expect("OP","~"); law <- expr(); if(take("OP",":")) count <- expr()
      return(node("draw",a,name=n,parents=parents,law=law,count=count))
    }
    binding()
  }
  local_stmt <- function(template=FALSE) {
    a <- i
    if(take("KEYWORD","output")) return(binding("output",TRUE,a))
    if(template && ctx("input") && at("NAME",offset=1L)) return(slot("input"))
    if(template && ctx("target") && at("NAME",offset=1L)) return(slot("target"))
    binding()
  }
  metric_stmt <- function() {
    if(ctx("input") && at("NAME",offset=1L)) return(slot("input"))
    if(ctx("target") && at("NAME",offset=1L)) return(slot("target"))
    binding()
  }
  eval_stmt <- function() {
    a <- i; n <- NULL
    if(at("NAME") && op("=",1L)) {n <- name();x <- rhs()} else x <- expr()
    node("evaluation",a,name=n,expression=x)
  }
  replication_stmt <- function() {
    a <- i; if(ctx("until") && !op("=",1L) && !op(":",1L)) {pop();x <- expr();return(node("until",a,expression=x))}
    binding()
  }
  aim <- function() {a <- i;v <- t$value[expect("STRING")];node("aim",a,value=v)}
  report_stmt <- function() {
    a <- i; if(at("NAME") && (op("=",1L)||op(":",1L))) return(binding())
    x <- expr();node("report_expression",a,expression=x)
  }
  inline_method <- function() {
    a <- i;expect("KEYWORD","method");n <- name()
    if(op("=")) {x <- rhs();return(node("method_reference",a,name=n,expression=x))}
    xs <- block(local_stmt);node("inline_method",a,name=n,body=xs)
  }
  component <- function() {
    a <- i; v <- value()
    if(kw("method")) return(inline_method())
    if(ctx("operation")) {pop();n <- name();xs <- block(local_stmt);return(node("operation",a,name=n,body=xs))}
    if(kw("methods")) {pop();xs <- block(inline_method);return(node("methods",a,body=xs))}
    if(kind()!="KEYWORD" || !v %in% c("aims","design","generate","targets","evaluate","replication")) fail("EXPECTED_COMPONENT","expected study component")
    pop()
    if(v %in% c("design","generate") && op("=")) {x <- rhs();return(node(paste0(v,"_reference"),a,expression=x))}
    f <- switch(v,aims=aim,design=design_stmt,generate=generator_stmt,targets=function() binding("target",TRUE),evaluate=eval_stmt,replication=replication_stmt)
    xs <- block(f);node(v,a,body=xs)
  }
  declaration <- function() {
    a <- i; v <- value()
    if(ctx("metric")) pop() else {
      if(kind()!="KEYWORD" || !v %in% c("study","design","generate","method","execute","report")) fail("EXPECTED_DECLARATION","expected module declaration")
      pop()
    }
    n <- name()
    if(v=="design" && op("=")) {x <- rhs();return(node("design_declaration_reference",a,name=n,expression=x))}
    f <- switch(v,study=component,design=design_stmt,generate=function() generator_stmt(TRUE),method=function() local_stmt(TRUE),metric=metric_stmt,execute=binding,report=report_stmt)
    prior <- report_mode;report_mode <<- v=="report"; on.exit({report_mode <<- prior})
    xs <- block(f);node(paste0(v,"_declaration"),a,name=n,body=xs)
  }
  # Structural grammar constraints on singleton study roles and method names.
  validate_study <- function(x) {
    roles <- c("aims","design","generate","targets","evaluate","replication")
    tags <- vapply(x$body,function(y) sub("_reference$","",y$tag),character(1))
    if(any(vapply(roles,function(r) sum(tags==r)!=1L,logical(1)))) fail("STUDY_COMPONENTS","study requires exactly six singleton components",match(x$span$byte_start,t$byte_start))
    methods <- list(); ops <- character()
    for(y in x$body) {
      if(y$tag %in% c("inline_method","method_reference")) methods <- c(methods,list(y))
      if(y$tag=="methods") methods <- c(methods,y$body)
      if(y$tag=="operation") ops <- c(ops,y$name)
    }
    if(!length(methods)) fail("STUDY_METHOD_REQUIRED","study requires at least one method",match(x$span$byte_start,t$byte_start))
    ns <- c(vapply(methods,function(y)y$name,character(1)),ops)
    if(anyDuplicated(ns)) fail("DUPLICATE_PROCEDURE","duplicate method or operation",match(x$span$byte_start,t$byte_start))
  }
  skip_nl(); a <- i
  if(mode=="expression") {x <- expr();skip_nl();if(!at("EOF")) fail("TRAILING_TOKEN","unexpected trailing token");return(list(schema="SimLang-AST-v0.1",mode=mode,tree=x))}
  ds <- list()
  if(at("EOF")) fail("EMPTY_MODULE","module must contain a declaration")
  while(!at("EOF")) {
    x <- declaration();if(x$tag=="study_declaration") validate_study(x)
    ds[[length(ds)+1L]] <- x
    if(!at("EOF")) {expect("NEWLINE");skip_nl()}
  }
  # Top-level execution/report requests may legitimately share a study name.
  list(schema="SimLang-AST-v0.1",mode=mode,tree=list(tag="module",span=list(byte_start=ds[[1L]]$span$byte_start,byte_end=tail(ds,1L)[[1L]]$span$byte_end,line=ds[[1L]]$span$line,column=ds[[1L]]$span$column),declarations=ds))
}
sl_parse <- function(data,profile,mode=c("module","expression"),max_depth=100L) sl_parse_tokens(sl_lex(data,profile),match.arg(mode),max_depth)
sl_parse_file <- function(path,profile,max_depth=100L) sl_parse_tokens(sl_lex_file(path,profile),"module",max_depth)
