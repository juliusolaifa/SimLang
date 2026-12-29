# C1.3F1: the two already qualified W3D literal law choices.
# No new law type, general distribution equality, parameter evaluation,
# sampler realization, or change to W3D scenario keys.
sl_c13f_descriptor <- function(a) {
    need<-sl_c12a_need
    a<-sl_b_ungroup(a)
    need(identical(a$tag,"call")&&identical(a$callee$tag,"name")&&a$callee$name %in% c("Normal","StudentT"),
        "DESIGN_DESCRIPTOR_PROFILE","registered W3D literal law choice required")
    law<-a$callee$name
    signature<-sl_c_lookup(sl_c_catalog(),"call",law)
    args<-sl_d4_args(a,signature)
    values<-lapply(args,function(x){
        x<-sl_b_ungroup(x)
        need(x$tag=="number"||(x$tag=="unary"&&x$operator %in% c("+","-")&&x$operand$tag=="number"),
             "DESIGN_DESCRIPTOR_PROFILE","exact literal parameters required")
        sl_f_literal(x)
    })
    expected<-if(law=="Normal")c("0","1")else"3"
    for(j in seq_along(values)){
        t<-sl_c_type(signature$domains[[j]])
        need(identical(sl_b_membership(t,values[[j]])$status,"satisfied"),
            "DESIGN_DESCRIPTOR_DOMAIN","law parameter violates mathematical domain")
        need(identical(values[[j]]$exact,sl_b_scalar(expected[j])$exact),
            "DESIGN_DESCRIPTOR_PROFILE","law parameters outside existing W3D profile")
    }
    # Canonical descriptor payload intentionally excludes original spelling;
    # original source syntax stays in the declaration/custody.
    list(kind=if(law=="Normal")"Normal"else"StudentT3",
         law=law,revision=signature$revision,
         parameters=setNames(lapply(expected,sl_b_scalar),names(args)),
         sampling_authorized=FALSE)
}
sl_c13f_kind <- function(v) {
    sl_c12a_need(is.list(v)&&identical(v$sampling_authorized,FALSE)&&v$kind %in% c("Normal","StudentT3"),
        "DESIGN_DESCRIPTOR_PROFILE","unknown descriptor identity")
    v$kind
}
sl_c13f_resolve <- function(source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c13d_core(source,profile,namespace,revision,name,kind,max_rows,TRUE,TRUE)
}
sl_c13f_check <- function(candidate,source,profile,namespace,revision,name,kind="template",max_rows=256L) {
    sl_c12a_need(identical(candidate,sl_c13f_resolve(source,profile,namespace,revision,name,kind,max_rows)),
        "DESIGN_REPLAY","descriptor design differs from source reconstruction")
    invisible(TRUE)
}
