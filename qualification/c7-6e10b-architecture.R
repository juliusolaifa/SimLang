args<-commandArgs(TRUE);stopifnot(length(args)==2L)
root<-normalizePath(args[1]);library(SimLang,lib.loc=normalizePath(args[2]))
repo<-dirname(root);ns<-asNamespace('SimLang')
k<-0L;check<-function(ok){if(!isTRUE(ok))stop(sprintf('E10B assertion %d failed: %s',k+1L,paste(deparse(substitute(ok)),collapse=' ')),call.=FALSE);k<<-k+1L}
o<-read.delim(file.path(repo,'planning','phase5-closure','c7-6e10a','CURRENT_OWNERSHIP.tsv'),stringsAsFactors=FALSE)
changed<-o[o$delta=='CHANGED',];check(nrow(o)==129L&&nrow(changed)==19L)
# Parse top-level function definitions without executing package source.
# Keep every occurrence so overrides are visible rather than silently lost.
definitions<-function(path){
    ast<-parse(path,keep.source=FALSE);out<-list()
    for(e in ast){
        if(!is.call(e)||length(e)!=3L||!is.symbol(e[[1L]])||
            !as.character(e[[1L]]) %in% c('<-','=','<<-')||!is.symbol(e[[2L]]))next
        r<-e[[3L]]
        if(is.call(r)&&is.symbol(r[[1L]])&&identical(as.character(r[[1L]]),'function')){
            n<-as.character(e[[2L]])
            out[[length(out)+1L]]<-list(name=n,expression=r)
        }
    }
    out
}
all_defs<-lapply(o$path,function(p)definitions(file.path(repo,p)));names(all_defs)<-o$path
owner<-list()
for(p in names(all_defs))for(d in all_defs[[p]])owner[[d$name]]<-c(owner[[d$name]],p)
delta<-list();edges<-list();flags<-list()
# Static references from codetools; dynamic dispatch and aliases are not
# assumed resolved. Function expressions are constructed, never invoked.
for(i in seq_len(nrow(changed))){
    path<-changed$path[i];base<-file.path(repo,'e10b-baseline',basename(path))
    old<-definitions(base);new<-all_defs[[path]]
    old_names<-vapply(old,function(x)x$name,character(1));new_names<-vapply(new,function(x)x$name,character(1))
    for(n in union(old_names,new_names)){
        a<-Filter(function(d)identical(d$name,n),old);b<-Filter(function(d)identical(d$name,n),new)
        state<-if(!length(a))'Added'else if(!length(b))'Removed'else if(identical(a,b))'Unchanged'else'Modified'
        if(state=='Unchanged')next
        delta[[length(delta)+1L]]<-data.frame(path=path,component=changed$components[i],symbol=n,change=state,
            old_definitions=length(a),new_definitions=length(b),current_owners=paste(owner[[n]],collapse=';'),stringsAsFactors=FALSE)
        if(!length(b))next
        check(exists(n,ns,inherits=FALSE))
        for(d in b){
            fun<-eval(d$expression,envir=ns)
            check(is.function(fun))
            g<-codetools::findGlobals(fun,merge=FALSE)
            for(m in sort(unique(c(g$functions,g$variables)))){
                if(!startsWith(m,'sl_'))next
                resolved<-exists(m,ns,inherits=FALSE)
                edges[[length(edges)+1L]]<-data.frame(caller=n,caller_path=path,callee=m,
                    reference=if(m %in% g$functions)'call'else'variable',
                    target_paths=paste(owner[[m]],collapse=';'),namespace_binding=resolved,stringsAsFactors=FALSE)
                if(!resolved)flags[[length(flags)+1L]]<-paste(n,m,sep=' -> ')
            }
        }
    }
}
check(length(delta)>0L&&length(edges)>0L)
d<-do.call(rbind,delta);e<-do.call(rbind,edges)
write.table(d,'e10b-function-delta.tsv',sep='\t',row.names=FALSE,quote=TRUE)
write.table(e,'e10b-symbol-edges.tsv',sep='\t',row.names=FALSE,quote=TRUE)
# Empty flag lists unlist to NULL, not a character vector. Preserve
# the empty inventory as a zero-line artifact and all nonempty entries.
flag_lines<-function(x)as.character(unlist(x,use.names=FALSE))
check(identical(flag_lines(list()),character(0)))
check(identical(flag_lines(list('a -> b','c -> d')),c('a -> b','c -> d')))
writeLines(flag_lines(flags),'e10b-unresolved-symbol-review.txt')
check(identical(readLines('e10b-unresolved-symbol-review.txt',warn=FALSE),flag_lines(flags)))
# Verify deliberately selected ownership boundaries against effective native
# bindings, not lexical name matching alone.
b<-read.delim(file.path(repo,'planning','phase5-closure','c7-6e10b','BOUNDARY_CONTRACTS.tsv'),stringsAsFactors=FALSE)
for(i in seq_len(nrow(b))){
    x<-b$caller[i];y<-b$callee[i]
    check(exists(x,ns,inherits=FALSE)&&exists(y,ns,inherits=FALSE))
    f<-get(x,ns,inherits=FALSE);g<-get(y,ns,inherits=FALSE)
    check(is.function(f)&&is.function(g)&&identical(environment(f),ns)&&identical(environment(g),ns))
    check(y %in% all.names(body(f),functions=TRUE,unique=TRUE))
    check(length(owner[[x]])>=1L&&length(owner[[y]])>=1L)
}
# Report unresolved static references as review obligations, not an assumed
# failure or success of dynamic dispatch. Do not claim global acyclicity.
cat(sprintf('ARCHITECTURE INVENTORY: %d changed function names; %d inferred symbol edges; %d unresolved reference occurrences; %d selected boundaries\n',nrow(d),nrow(e),length(flags),nrow(b)))
cat(sprintf('C7.6E10B SCOPED NATIVE FUNCTION BOUNDARY PASS; %d focused assertions; 19 changed files, static delta and namespace boundary inventory; dynamic behavior and residual applicability review remain open\n',k))
