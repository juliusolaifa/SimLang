# Exact source arithmetic on a bounded decimal grid, separate from binary64
# realization. Observations and caller-provided approximations are excluded.
sl_structured_decimal_local <- function(x, bindings, aliases=list(), depth=0L, grids=list()) {
    if(depth>32L)return(NULL)
    x <- sl_b_ungroup(x)
    scale <- 1e6
    bounded <- function(z) {
        if(is.null(z)||any(!is.finite(z)|abs(z)>4096e6|z!=trunc(z)))return(NULL)
        z
    }
    eval <- function(a)sl_structured_decimal_local(a,bindings,aliases,depth+1L,grids)
    if(x$tag=="number"){
        q<-sl_c_rat(sl_b_scalar(x$value))
        if(is.null(q)||scale%%q[[2L]]!=0)return(NULL)
        return(bounded(q[[1L]]*(scale/q[[2L]])))
    }
    if(x$tag=="name"){
        if(!is.null(grids[[x$name]]))return(bounded(grids[[x$name]]))
        q<-sl_c_rat(bindings[[x$name]])
        if(!is.null(q)&&scale%%q[[2L]]==0)return(bounded(q[[1L]]*(scale/q[[2L]])))
        if(!is.null(aliases[[x$name]]))return(eval(aliases[[x$name]]))
        return(NULL)
    }
    if(x$tag=="unary"&&x$operator%in%c("+","-")){
        a<-eval(x$operand)
        if(!is.null(a))return(if(x$operator=="+")a else -a)
    }
    if(x$tag=="binary"&&x$operator%in%c("+","-","*","/","@")){
        a<-eval(x$left);b<-eval(x$right)
        if(is.null(a)||is.null(b))return(NULL)
        if(x$operator=="@"){
            if(!length(a)||!length(b))return(NULL)
            left<-if(is.matrix(a))a else matrix(a,1L)
            right<-if(is.matrix(b))b else matrix(b,ncol=1L)
            if(ncol(left)!=nrow(right)||max(abs(left))*max(abs(right))*ncol(left)>2^53-1)return(NULL)
            product<-left%*%right
            if(any(product%%scale!=0))return(NULL)
            if(!is.matrix(a)||!is.matrix(b))product<-as.double(product)
            return(bounded(product/scale))
        }
        if(x$operator=="/"){
            if(length(b)!=1L||b==0||any((a*scale)%%b!=0))return(NULL)
            return(bounded(a*scale/b))
        }
        if(length(a)!=1L&&length(b)!=1L&&(!identical(dim(a),dim(b))||length(a)!=length(b)))
            return(NULL)
        if(x$operator=="*"){
            product<-a*b
            if(any(abs(product)>2^53-1|product%%scale!=0))return(NULL)
            return(bounded(product/scale))
        }
        return(bounded(if(x$operator=="+")a+b else a-b))
    }
    if(x$tag=="index"){
        a<-eval(x$object)
        if(is.null(a))return(NULL)
        shape<-if(is.null(dim(a)))length(a)else dim(a)
        if(length(shape)!=length(x$selectors))return(NULL)
        ix<-Map(function(sel,n){
            if(sel$tag=="all")return(seq_len(n))
            i<-eval(sel)
            if(length(i)==1L&&i%%scale==0&&i>=scale&&i<=n*scale)i/scale else NULL
        },x$selectors,shape)
        if(any(lengths(ix)==0L))return(NULL)
        return(do.call(`[`,c(list(a),ix)))
    }
    if(x$tag=="call"&&identical(x$callee$tag,"name")&&length(x$arguments)==1L){
        arg<-sl_b_ungroup(x$arguments[[1L]]$expression)
        name<-x$callee$name
        if(name=="transpose"){
            a<-eval(arg)
            if(is.matrix(a))return(t(a))
            return(NULL)
        }
        if(name%in%c("identity","zero")){
            n<-eval(arg)
            if(length(n)!=1L||n%%scale!=0||n<scale||n>64*scale)return(NULL)
            return(if(name=="identity")scale*diag(n/scale)else numeric(n/scale))
        }
        row<-function(a){
            a<-sl_b_ungroup(a)
            if(a$tag!="sequence")return(NULL)
            z<-lapply(a$items,eval)
            if(any(lengths(z)!=1L))return(NULL)
            as.double(unlist(z,use.names=FALSE))
        }
        if(name=="vector")return(row(arg))
        if(name=="matrix"&&arg$tag=="sequence"){
            rows<-lapply(arg$items,row)
            if(length(rows)>0L&&length(unique(lengths(rows)))==1L&&length(rows[[1L]])>0L)
                return(do.call(rbind,rows))
        }
    }
    NULL
}

sl_rc2_covariance_source_local <- function(law,entries,premises) {
    law<-sl_b_ungroup(law)
    if(!identical(law$tag,"call")||!identical(law$callee$name,"MVNormal"))return(NULL)
    args<-sl_d4_args(law,sl_c_lookup(sl_c_catalog(),"call","MVNormal"))
    aliases<-lapply(Filter(function(e)identical(e$form,"alias")&&!length(e$parents),entries),
        function(e)e$rule$expression)
    sl_structured_decimal_local(args$covariance,lapply(premises,function(x)x$premise),aliases)
}

sl_rc2_strict_pd_local <- function(exact_grid,represented) {
    if(!is.matrix(exact_grid)||!identical(dim(exact_grid),dim(represented))||
        nrow(exact_grid)!=ncol(exact_grid)||nrow(exact_grid)>4L)return(NULL)
    if(any(exact_grid!=t(exact_grid)))return(sl_rc2_invalid("COVARIANCE_NOT_PSD"))
    if(any(represented!=t(represented)))return(sl_rc2_withheld("COVARIANCE_PROJECTION_UNRESOLVED"))
    n<-nrow(exact_grid)
    decimal<-function(i)sl_b_decimal(paste0(format(i,scientific=FALSE,trim=TRUE),"e-6"))
    error<-1
    for(i in seq_along(exact_grid)){
        b<-sl_a4_dyadic_decimal(represented[[i]])
        if(sl_d4_signed_cmp(b,decimal(exact_grid[[i]]-error))<0||
            sl_d4_signed_cmp(b,decimal(exact_grid[[i]]+error))>0)
            return(sl_rc2_withheld("COVARIANCE_PROJECTION_UNRESOLVED"))
    }
    # Exact integer Laplace sums are bounded by 4! * 512^4, below 2^53.
    minors<-function(z,shift=0){
        diag(z)<-diag(z)-shift
        g<-Reduce(sl_b_gcd,as.double(z))
        if(g>0)z<-z/g
        if(max(abs(z))>512)return(NULL)
        lapply(seq_len(n),function(k)vapply(utils::combn(n,k,simplify=FALSE),
            function(idx)sl_b_det(z[idx,idx,drop=FALSE]),numeric(1)))
    }
    source_minors<-minors(exact_grid)
    if(!is.null(source_minors)&&any(unlist(source_minors)<0))
        return(sl_rc2_invalid("COVARIANCE_NOT_PSD"))
    for(margin in c(250000,100000,10000,1000)){
        if(n*error>=margin)next
        witness<-minors(exact_grid,margin)
        if(!is.null(witness)&&all(unlist(witness)>0))
            return(list(source_grid=as.list(sprintf("%.0f",as.double(t(exact_grid)))),shape=as.list(dim(exact_grid)),
                denominator=1000000L,entry_error_numerator=as.integer(error),
                strict_pd_margin_numerator=as.integer(margin),
                positive_minors=lapply(witness,function(z)as.list(sprintf("%.0f",z))),
                represented_sha256=sl_w1e4_hash(as.list(vapply(as.double(t(represented)),sl_a4_hex,character(1))))))
    }
    NULL
}

sl_rc1_exact_vector_target_local <- function(t,a,types) {
    need<-sl_c12a_need
    t<-sl_c_resolve_extents_local(t,list())
    n<-unique(c(sl_b_dim_names(a),unlist(lapply(t$dimensions,function(d)d$dependencies),use.names=FALSE)))
    need(all(n%in%names(types)),"STRUCTURED_TARGET_CONTEXT","unknown exact vector premise")
    ctx<-types[sort(n,method="radix")]
    contract<-sl_c_infer(a,lapply(ctx,sl_c_binding,authorized=TRUE))
    sl_rc1_expression_contract_local(contract)
    need(identical(contract$type$kind,"array")&&length(contract$type$dimensions)==1L,
        "STRUCTURED_TARGET_RULE","exact vector expression required")
    p<-sl_d_target_contract("estimand",t,sl_ast_payload(a),ctx,"scenario","original","vector_coordinates")
    p$exact_vector_expression<-contract
    uses<-sl_rc1_vector_value_dependencies_local(a)
    if(!is.null(uses))p$shape_only_context<-as.list(setdiff(n,uses$value))
    sl_i3_canonical(p)
}

sl_rc1_exact_vector_reference_local <- function(target,profile,identity) {
    inputs<-sl_d_context_values(identity)
    types<-target$context_schema
    dimensions<-Map(function(t,x)sl_b_dim_binding(t$domain,x,TRUE),types,inputs)
    env<-lapply(types,sl_c_binding,authorized=TRUE)
    store<-Map(function(t,x)sl_e4_input(sl_m1_exact_scalar_local(t,x,"vector-reference"),t),types,inputs)
    r<-sl_e4_core("exact vector target",profile,env,store,"vector-reference",
        ast=target$definition,dimensions=dimensions)
    t<-sl_d_target_array_type(target$carrier,types,inputs)
    sl_w1b_need(sl_d4_exact(r)&&identical(t,r$outcome$type),"RC1_REFERENCE",
        "exact represented vector target with matching carrier required")
    items<-lapply(sl_c4_values(r$outcome),function(x){
        z<-sl_a4_dyadic_decimal(x)
        paste0(if(z$sign<0L)"-"else"",z$digits,"e",z$exponent)
    })
    sl_c4_realize(t,items,"literal","rc1-structured-reference",sl_c4_shape(t))
}

# In this elementwise constructor subset, extent operands change only the
# number of entries. Any unrecognized construction conservatively leaves
# all of its context truth-bearing under the unchanged grant rules.
sl_rc1_vector_value_dependencies_local <- function(x) {
    x<-sl_b_ungroup(x)
    if(x$tag=="number")return(list(value=character()))
    if(x$tag=="name")return(list(value=x$name))
    if(sl_f_call(x,"vector",1L)){
        a<-sl_b_ungroup(x$arguments[[1L]]$expression)
        if(a$tag=="sequence"){
            items<-lapply(a$items,sl_rc1_vector_value_dependencies_local)
            if(!any(vapply(items,is.null,logical(1))))
                return(list(value=unique(as.character(unlist(lapply(items,`[[`,"value"))))))
        }
    }
    if(sl_f_call(x,"zero",1L))return(list(value=character()))
    if(x$tag=="unary"&&x$operator%in%c("+","-"))
        return(sl_rc1_vector_value_dependencies_local(x$operand))
    if(x$tag=="binary"&&x$operator%in%c("+","-","*","/")){
        a<-sl_rc1_vector_value_dependencies_local(x$left)
        b<-sl_rc1_vector_value_dependencies_local(x$right)
        if(!is.null(a)&&!is.null(b))return(list(value=union(a$value,b$value)))
    }
    NULL
}
