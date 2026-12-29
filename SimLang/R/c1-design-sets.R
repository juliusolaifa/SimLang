# C1.3E: exact common-schema set operations and coordinate projection.
# Source-bound assignment lineage is not data reuse or scientific admission.
sl_c13e_sets <- function(op,left,right,max_rows) {
    need<-sl_c12a_need
    need(op %in% c("union","intersect","difference"),"DESIGN_OPERATOR","unsupported set operator")
    need(identical(left$types,right$types),"DESIGN_SCHEMA","compatible exact common schema required")
    la<-left$assignments;ra<-right$assignments
    ln<-as.character(names(la));rn<-as.character(names(ra))
    ids<-switch(op,union=union(ln,rn),intersect=intersect(ln,rn),difference=setdiff(ln,rn))
    ids<-sort(ids,method="radix")
    need(length(ids)<=max_rows,"DESIGN_RESOURCE","set materialization budget exceeded")
    rows<-list();ledger<-list()
    for(id in ids){
        l<-id %in% ln;r<-id %in% rn
        if(l&&r)need(identical(la[[id]],ra[[id]]),"DESIGN_IDENTITY","inconsistent exact assignment identity")
        rows[[id]]<-if(l)la[[id]]else ra[[id]]
        ledger[[id]]<-list(left=if(l)id else NULL,right=if(r)id else NULL)
    }
    public<-sort(intersect(as.character(unlist(left$public_requested,use.names=FALSE)),
                          as.character(unlist(right$public_requested,use.names=FALSE))),method="radix")
    list(form=op,types=left$types,assignments=rows,public_requested=as.list(public),
         operands=list(left,right),lineage=ledger)
}
sl_c13e_project <- function(operand,selection,max_rows) {
    need<-sl_c12a_need
    a<-sl_b_ungroup(selection)
    need(a$tag=="sequence"&&all(vapply(a$items,function(x)identical(x$tag,"string"),logical(1))),
         "DESIGN_ARGUMENT","factors must be a literal sequence of strings")
    nn<-vapply(a$items,function(x)x$value,character(1))
    need(!anyDuplicated(nn)&&all(nn %in% names(operand$types)),
         "DESIGN_SCHEMA","distinct declared projection factors required")
    nn<-sort(nn,method="radix")
    types<-if(length(nn))operand$types[nn]else list()
    rows<-list();ledger<-list()
    for(old in names(operand$assignments)){
        r<-if(length(nn))operand$assignments[[old]][nn]else list()
        id<-sl_c13a_row_token(r,types)
        if(id %in% names(rows)){
            need(identical(rows[[id]],r),"DESIGN_IDENTITY","inconsistent exact projected identity")
        }else{
            need(length(rows)<max_rows,"DESIGN_RESOURCE","projection materialization budget exceeded")
            rows[[id]]<-r
            ledger[[id]]<-list()
        }
        ledger[[id]]<-c(ledger[[id]],list(old))
    }
    ix<-if(length(rows))order(names(rows),method="radix")else integer()
    public<-sort(intersect(nn,as.character(unlist(operand$public_requested,use.names=FALSE))),method="radix")
    list(form="project",types=types,assignments=rows[ix],public_requested=as.list(public),
         factors=as.list(nn),operands=list(operand),lineage=ledger[ix])
}
sl_c13e_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c13d_core(source,profile,namespace,revision,name,kind,max_rows,TRUE)
}
sl_c13e_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13e_resolve(source,profile,namespace,revision,name,kind,max_rows)),
         "DESIGN_REPLAY","set design differs from source reconstruction")
    invisible(TRUE)
}
