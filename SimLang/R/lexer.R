# SimLang I1: base R reference lexer, no host parsing or evaluation of DSL.
# Source input is raw bytes. All token values are strings, never host numbers.
sl_read_tsv <- function(path, types) {
  read.delim(path, header=TRUE, sep="\t", quote="", comment.char="",
             colClasses=types, na.strings=NULL, check.names=FALSE,
             stringsAsFactors=FALSE, fileEncoding="UTF-8")
}
sl_profile <- function(directory) {
  p <- sl_read_tsv(file.path(directory,"properties.tsv"), rep("integer",7L))
  stopifnot(p$lo[1L]==0L, tail(p$hi,1L)==1114111L,
            all(head(p$hi,-1L)+1L==tail(p$lo,-1L)))
  decode_parts <- function(file) {
    t <- sl_read_tsv(file.path(directory,file), c("integer","character"))
    stopifnot(!anyDuplicated(t$cp))
    setNames(lapply(strsplit(t$parts,",",fixed=TRUE),as.integer),as.character(t$cp))
  }
  co <- sl_read_tsv(file.path(directory,"compose.tsv"),rep("integer",3L))
  keys <- paste(co$a,co$b,sep=":"); stopifnot(!anyDuplicated(keys))
  list(ucd="15.1.0", properties=p, nfd=decode_parts("nfd.tsv"),
       nfkd=decode_parts("nfkd.tsv"), compose=setNames(co$cp,keys))
}
sl_prop <- function(profile, cp, field) {
  if (!length(cp)) return(integer())
  profile$properties[[field]][findInterval(cp,profile$properties$lo)]
}
sl_normalize <- function(cp, profile, compatibility=FALSE) {
  if (!length(cp) || all(cp<128L)) return(cp)
  map <- if (compatibility) profile$nfkd else profile$nfd
  d <- unlist(lapply(cp,function(c) {
    v <- map[[as.character(c)]]; if(is.null(v)) c else v
  }),use.names=FALSE)
  # Stable canonical combining-class ordering, never crossing a starter.
  cl <- sl_prop(profile,d,"ccc")
  if(length(d)>1L) for(i in seq.int(2L,length(d))) {
    j <- i
    while(j>1L && cl[j]!=0L && cl[j-1L]>cl[j]) {
      tmp <- d[j]; d[j] <- d[j-1L]; d[j-1L] <- tmp
      tmp <- cl[j]; cl[j] <- cl[j-1L]; cl[j-1L] <- tmp; j <- j-1L
    }
  }
  # Canonical composition, including algorithmic Hangul L+V and LV+T.
  pair <- function(a,b) {
    if(a>=4352L && a<4371L && b>=4449L && b<4470L)
      return(44032L+(a-4352L)*588L+(b-4449L)*28L)
    if(a>=44032L && a<=55203L && (a-44032L)%%28L==0L && b>4519L && b<4547L)
      return(a+b-4519L)
    z <- unname(profile$compose[paste(a,b,sep=":")]); if(is.na(z)) NA_integer_ else z
  }
  out <- integer(length(d)); used <- 1L; out[1L] <- d[1L]
  starter <- if(cl[1L]==0L) 1L else 0L; last <- cl[1L]
  if(length(d)>1L) for(i in seq.int(2L,length(d))) {
    c <- d[i]; cc <- cl[i]; composed <- NA_integer_
    if(starter>0L && (last==0L || last<cc)) composed <- pair(out[starter],c)
    if(!is.na(composed)) out[starter] <- composed else {
      used <- used+1L; out[used] <- c
      if(cc==0L) starter <- used
      last <- cc
    }
  }
  out[seq_len(used)]
}
sl_text <- function(cp) if(length(cp)) intToUtf8(cp) else ""
sl_pos <- function(cp) {
  # End position of a validated prefix. A leading BOM is not a column.
  ln <- 1L; col <- 1L; prev <- -1L
  if(length(cp)) for(i in seq_along(cp)) {
    c <- cp[i]
    if(i==1L && c==65279L) {prev <- c; next}
    if(c==13L) {ln <- ln+1L; col <- 1L} else if(c==10L) {
      if(prev!=13L) ln <- ln+1L; col <- 1L
    } else col <- col+1L
    prev <- c
  }
  c(line=ln,column=col)
}
sl_error <- function(code, message, start, end, line, column) {
  stop(structure(list(message=sprintf("%s at %d:%d (byte %d)",message,line,column,start),
                      call=NULL,code=code,byte_start=start,byte_end=end,
                      line=unname(line),column=unname(column)),
                 class=c("simlang_lex_error","error","condition")))
}
sl_decode <- function(data) {
  if(!is.raw(data)) stop("sl_lex requires raw UTF-8 bytes")
  b <- as.integer(data); n <- length(b); cp <- integer(n); starts <- integer(n+1L)
  i <- 1L; k <- 0L
  while(i<=n) {
    a <- b[i]; w <- if(a<128L) 1L else if(a>=194L && a<=223L) 2L else if(a>=224L && a<=239L) 3L else if(a>=240L && a<=244L) 4L else 0L
    bad <- w==0L || i+w-1L>n
    if(!bad && w>1L) {
      rest <- b[seq.int(i+1L,i+w-1L)]
      bad <- any(rest<128L | rest>191L) || (a==224L && rest[1L]<160L) ||
        (a==237L && rest[1L]>159L) || (a==240L && rest[1L]<144L) || (a==244L && rest[1L]>143L)
    }
    if(bad) {
      pos <- sl_pos(cp[seq_len(k)])
      sl_error("INVALID_UTF8","invalid UTF-8",i-1L,i,pos[1L],pos[2L])
    }
    val <- if(w==1L) a else a-c(0L,192L,224L,240L)[w]
    if(w>1L) for(v in rest) val <- val*64L+v-128L
    k <- k+1L; cp[k] <- val; starts[k] <- i-1L; i <- i+w
  }
  starts[k+1L] <- n
  list(cp=cp[seq_len(k)],offset=starts[seq_len(k+1L)])
}
sl_lex <- function(data, profile) {
  x <- sl_decode(data); cp <- x$cp; off <- x$offset; n <- length(cp)
  begin <- if(n>0L && cp[1L]==65279L) 2L else 1L
  forbidden <- which(sl_prop(profile,cp,"forbidden")==1L & seq_along(cp)>=begin)
  if(length(forbidden)) {
    j <- forbidden[1L]; pos <- sl_pos(cp[seq_len(j-1L)])
    sl_error("FORBIDDEN_CODEPOINT",sprintf("forbidden U+%04X",cp[j]),off[j],off[j+1L],pos[1L],pos[2L])
  }
  st <- c(sl_prop(profile,cp,"start")==1L,FALSE)
  ct <- c(sl_prop(profile,cp,"cont")==1L,FALSE)
  # Sentinel is never emitted. Text excludes NUL by source precheck.
  chars <- c(if(length(cp)) intToUtf8(cp,multiple=TRUE) else character(),"")
  chars_cp <- c(cp,-1L)
  keywords <- strsplit("study aims design generate targets methods method output evaluate replication report execute where and or not in true false"," ",fixed=TRUE)[[1L]]
  domains <- setNames(c("Real","PositiveReal","NonnegativeReal","Integer","Natural","PositiveInteger","Rational","Boolean"),
                      c("\u211d","\u211d\u208a","\u211d\u2080\u208a","\u2124","\u2115","\u2115\u208a","\u211a","\U0001d539"))
  compounds <- names(domains)[c(3L,2L,6L)]
  alias <- setNames(c("<=",">=","!=","-","*","/","and","or","not","in","not in","union_infix","intersect_infix"),
                    c("\u2264","\u2265","\u2260","\u2212","\u00d7","\u00f7","\u2227","\u2228","\u00ac","\u2208","\u2209","\u222a","\u2229"))
  math <- setNames(c("sum","product","integrate","gradient"),c("\u2211","\u220f","\u222b","\u2207"))
  sup <- utf8ToInt("\u2070\u00b9\u00b2\u00b3\u2074\u2075\u2076\u2077\u2078\u2079")
  signs <- c(8304L+10L,8304L+11L) # U+207A, U+207B
  esc <- setNames(c('"','\\','\n','\t','\r'),c('"','\\','n','t','r'))
  ops <- c("::","==","!=","<=",">=","=","<",">","+","-","*","/","^","@","~","|",":",".",",","(",")","[","]","{","}")
  badops <- c("<-","**","&&","||","%*%")
  # Preallocated columnar token transport; positions are original bytes/code points.
  kind <- value <- lexeme <- character(n+1L)
  bs <- be <- lines <- cols <- integer(n+1L)
  i <- begin; line <- 1L; column <- 1L; k <- 0L
  piece <- function(a,b) if(b>a) paste0(chars[seq.int(a,b-1L)],collapse="") else ""
  matches <- function(s) {w <- nchar(s,type="chars"); i+w-1L<=n && piece(i,i+w)==s}
  first_match <- function(v) {for(s in v) if(matches(s)) return(s); NULL}
  digit <- function(j) j<=n && chars_cp[j]>=48L && chars_cp[j]<=57L
  err <- function(code,msg) sl_error(code,msg,off[i],off[min(i+1L,n+1L)],line,column)
  emit <- function(ty,v,j) {
    k <<- k+1L; kind[k] <<- ty; value[k] <<- v; lexeme[k] <<- piece(i,j)
    bs[k] <<- off[i]; be[k] <<- off[j]; lines[k] <<- line; cols[k] <<- column
    column <<- column+j-i; i <<- j
  }
  while(i<=n) {
    c <- chars[i]; u <- chars_cp[i]
    if(c %in% c(" ","\t")) {i <- i+1L; column <- column+1L; next}
    if(c %in% c("\r","\n")) {
      j <- i+if(c=="\r" && chars[i+1L]=="\n") 2L else 1L
      emit("NEWLINE","\n",j); line <- line+1L; column <- 1L; next
    }
    if(c=="#") {
      while(i<=n && !chars[i] %in% c("\r","\n")) {i <- i+1L; column <- column+1L}; next
    }
    if(c=='"') {
      j <- i+1L; v <- character(0L)
      while(j<=n && chars[j]!='"') {
        if(chars[j] %in% c("\r","\n","\t")) err("RAW_STRING_WHITESPACE","raw whitespace in string")
        if(chars[j]=='\\') {
          j <- j+1L
          if(j>n || !chars[j] %in% names(esc)) err("INVALID_ESCAPE","invalid escape")
          v <- c(v,unname(esc[chars[j]]))
        } else v <- c(v,chars[j])
        j <- j+1L
      }
      if(j>n) err("UNTERMINATED_STRING","unterminated string")
      emit("STRING",paste0(v,collapse=""),j+1L); next
    }
    if(u %in% c(sup,signs)) {
      j <- i+as.integer(u %in% signs); start_digits <- j
      while(j<=n && chars_cp[j] %in% sup) j <- j+1L
      if(j==start_digits) err("SUPERSCRIPT_SIGN","superscript sign requires digits")
      if(j<=n && (chars_cp[j] %in% signs || ct[j])) err("SUPERSCRIPT_BOUNDARY","invalid superscript boundary")
      ds <- paste0(match(chars_cp[seq.int(start_digits,j-1L)],sup)-1L,collapse="")
      ds <- sub("^0+","",ds); if(ds=="") ds <- "0"
      if(u==signs[2L] && ds!="0") ds <- paste0("-",ds)
      emit("SUP_POWER",ds,j); next
    }
    if(digit(i)) {
      j <- i+1L; while(digit(j)) j <- j+1L
      if(chars[j]=="." && digit(j+1L)) {j <- j+2L; while(digit(j)) j <- j+1L}
      if(chars[j] %in% c("e","E")) {
        e <- j+1L; if(chars[e] %in% c("+","-","\u2212")) e <- e+1L
        if(digit(e)) {j <- e+1L; while(digit(j)) j <- j+1L}
      }
      if(j<=n && (ct[j] || chars[j]==".")) err("NUMERIC_BOUNDARY","invalid numeric boundary")
      emit("NUMBER",gsub("\u2212","-",piece(i,j),fixed=TRUE),j); next
    }
    special <- if(u %in% c(8477L,8469L)) first_match(compounds) else NULL
    if(!is.null(special)) {
      j <- i+nchar(special,type="chars")
      if(j<=n && (ct[j] || chars[j]=="\u208a")) err("DOMAIN_BOUNDARY","invalid domain boundary")
      emit("DOMAIN",unname(domains[special]),j); next
    }
    if(st[i]) {
      j <- i+1L; while(ct[j]) j <- j+1L
      normalized <- sl_normalize(cp[seq.int(i,j-1L)],profile)
      if(sl_prop(profile,normalized[1L],"start")!=1L || any(sl_prop(profile,normalized[-1L],"cont")!=1L))
        err("NORMALIZED_IDENTIFIER","invalid normalized identifier")
      v <- sl_text(normalized); ty <- "NAME"
      if(v %in% names(domains)) {ty <- "DOMAIN"; v <- unname(domains[v])} else if(v %in% unname(domains)) {
        ty <- "DOMAIN"
      } else if(v=="Inf") {ty <- "INFINITY"} else if(v %in% keywords) {ty <- "KEYWORD"}
      emit(ty,v,j); next
    }
    if(c %in% names(math)) {emit("MATH_CALL",unname(math[c]),i+1L); next}
    if(c=="\u221e") {emit("INFINITY","Inf",i+1L); next}
    if(c %in% names(alias)) {v <- unname(alias[c]); emit(if(v %in% keywords) "KEYWORD" else "OP",v,i+1L); next}
    if(!is.null(first_match(badops))) err("UNSUPPORTED_OPERATOR","unsupported operator")
    if(c=="." && digit(i+1L)) err("LEADING_DECIMAL_POINT","leading decimal point")
    op <- first_match(ops)
    if(!is.null(op)) {emit("OP",op,i+nchar(op,type="chars")); next}
    err("UNSUPPORTED_CODEPOINT",sprintf("unsupported U+%04X",u))
  }
  emit("EOF","",n+1L); take <- seq_len(k)
  data.frame(kind=kind[take],value=value[take],raw=lexeme[take],byte_start=bs[take],byte_end=be[take],
             line=lines[take],column=cols[take],stringsAsFactors=FALSE)
}
sl_lex_file <- function(path, profile) {
  con <- file(path,"rb"); on.exit(close(con)); sl_lex(readBin(con,"raw",n=file.info(path)$size),profile)
}
# Advisory only: whole-source heuristic, NOT namespace-aware UTS #39.
sl_name_warnings <- function(tokens, profile) {
  names_seen <- new.env(hash=TRUE,parent=emptyenv()); notes <- list()
  for(i in which(tokens$kind=="NAME")) {
    v <- tokens$value[i]; cp <- utf8ToInt(v)
    key <- sl_text(sl_normalize(cp,profile,compatibility=TRUE))
    previous <- names_seen[[key]]
    if(!is.null(previous) && previous!=v) notes[[length(notes)+1L]] <- list(code="compatibility_collision",name=v,other=previous,token=i)
    names_seen[[key]] <- v
    scripts <- unique(sl_prop(profile,cp,"script")); scripts <- scripts[scripts!=0L]
    if(length(scripts)>1L) notes[[length(notes)+1L]] <- list(code="mixed_script",name=v,token=i)
  }
  notes
}
