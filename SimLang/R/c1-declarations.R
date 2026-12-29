# C1.2A: common source-bound declaration candidate on the I3A syntax registry.
# This is collection and contract ownership, NOT a closed scientific IR.
# No type admission, default expansion, evaluation, randomization or dispatch.
sl_c12a_fail <- function(code, message, owner=NULL, position=NULL) {
    stop(structure(list(message=message,call=NULL,code=code,owner=owner,position=position),
                   class=c("simlang_c12a_error","error","condition")))
}
sl_c12a_need <- function(ok,code,message,owner=NULL,position=NULL) {
    if(!isTRUE(ok)) sl_c12a_fail(code,message,owner,position)
}
sl_c12a_body <- function(record) {
    k<-record$key; body<-record$payload$body
    if(is.null(body)) return(list(owner=k,entries=list(),pending_reference=TRUE))
    # Value bindings, formal target identities and producer ports are separate
    # namespaces. Do not infer visibility or type compatibility from collection.
    entries<-list(); seen<-list(value=character(),target=character(),port=character())
    for(i in seq_along(body)) {
        x<-body[[i]]
        space<-switch(x$tag,binding="value",draw="value",input_slot="value",
                      target_slot="target",output="port",NULL)
        if(!is.null(space)) {
            n<-sl_i3_id(x$name)
            sl_c12a_need(!n %in% seen[[space]],"DUPLICATE_LOCAL",
                         paste("duplicate",space,"declaration:",n),k,as.integer(i))
            seen[[space]]<-c(seen[[space]],n)
        }
        entries[[i]]<-list(position=as.integer(i),form=x$tag,namespace=space,
                           name=x$name,owner=k,syntax=x)
    }
    list(owner=k,entries=entries,pending_reference=FALSE)
}
sl_c12a_collect <- function(source,profile,namespace,revision) {
    sl_c12a_need(is.raw(source),"SOURCE","raw source required")
    namespace<-sl_i3_id(namespace);revision<-sl_i3_id(revision)
    ast<-sl_parse(source,profile,"module")
    idx<-sl_i3a_index(ast,namespace,revision)
    reg<-idx$registry;sl_reg_check(reg)
    roles<-c(aim="A",design="D",generator="G",target="T",method="M",
             evaluation="E",replication="R")
    roots<-lapply(idx$roots,function(r){
        sl_reg_get(reg,r$study,"study")
        sl_c12a_need(identical(names(r$roles),names(roles)),"ROLE_SCHEMA","seven responsibility collections required",r$study)
        B<-setNames(lapply(names(roles),function(kind){
            refs<-r$roles[[kind]]
            for(k in refs) sl_reg_get(reg,k,kind)
            refs
        }),unname(roles))
        for(k in r$auxiliary)sl_reg_get(reg,k,"operation")
        list(study=r$study,B=B,auxiliary=r$auxiliary)
    })
    contracts<-Filter(function(r) r$key$kind %in% c("generator","method","operation","metric"),reg$records)
    bodies<-lapply(contracts,sl_c12a_body)
    names(bodies)<-vapply(contracts,function(r)sl_key_token(r$key),character(1))
    # Requests retain their original unresolved dispositions; a syntax alias
    # or closed syntax registry never proves scientific applicability.
    list(schema="SimLang-C1.2A-declaration-candidate-v0.1",
         source_sha256=digest::digest(source,algo="sha256",serialize=FALSE),
         namespace=namespace,revision=revision,
         index=idx,roots=roots,bodies=bodies,
         pending=idx$pending,status="collected_unelaborated",
         scientific_ir=FALSE,scientific_admission=FALSE,runnable=FALSE,dispatch_authorized=FALSE)
}
sl_c12a_check <- function(candidate,source,profile,namespace,revision) {
    expected<-sl_c12a_collect(source,profile,namespace,revision)
    sl_c12a_need(identical(candidate,expected),"DECLARATION_REPLAY","candidate differs from source-bound reconstruction")
    invisible(TRUE)
}
