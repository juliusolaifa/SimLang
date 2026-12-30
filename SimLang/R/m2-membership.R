# Exact binary64 membership for the authorized represented PSD(2) carrier.
sl_m2_dyadic_local <- function(value) {
    octets <- as.integer(writeBin(abs(value),raw(),size=8L,endian="big"))
    exponent <- octets[[1L]]*16L + octets[[2L]] %/% 16L
    mantissa <- as.double(octets[[2L]] %% 16L)
    for(octet in octets[3:8])mantissa <- 256*mantissa + octet
    list(mantissa=mantissa+if(exponent==0L)0 else 2^52,
        exponent=if(exponent==0L)-1074L else exponent-1075L)
}

sl_m2_dyadic_product_local <- function(a,b) {
    radix <- 65536
    limbs <- function(x) floor(x / radix^(0:3)) %% radix
    left <- limbs(a$mantissa)
    right <- limbs(b$mantissa)
    coefficients <- numeric(8L)
    for(i in 1:4)for(j in 1:4)
        coefficients[[i+j-1L]] <- coefficients[[i+j-1L]] + left[[i]]*right[[j]]
    for(i in seq_len(7L)){
        carry <- floor(coefficients[[i]]/radix)
        coefficients[[i]] <- coefficients[[i]]-carry*radix
        coefficients[[i+1L]] <- coefficients[[i+1L]]+carry
    }
    bits <- unlist(lapply(coefficients,function(x) as.integer(intToBits(as.integer(x))[1:16])),
        use.names=FALSE)
    nonzero <- which(bits!=0L)
    if(!length(nonzero))return(list(top=-Inf,bits=integer()))
    high <- max(nonzero)
    list(top=a$exponent+b$exponent+high,bits=rev(bits[seq_len(high)]))
}

sl_m2_psd2_local <- function(values,shape) {
    if(!identical(shape,c(2L,2L))||!is.double(values)||length(values)!=4L||
        any(!is.finite(values)))return("invalid")
    if(values[[2L]]!=values[[3L]]||any(values[c(1L,4L)]<0))return("violated")
    sl_w1b_need(sl_a4_binary64(),
        "M2_PSD_PLATFORM","registered binary64 representation required")
    factors <- lapply(values[c(1L,2L,4L)],sl_m2_dyadic_local)
    left <- sl_m2_dyadic_product_local(factors[[1L]],factors[[3L]])
    right <- sl_m2_dyadic_product_local(factors[[2L]],factors[[2L]])
    if(left$top!=right$top)return(if(left$top>right$top)"satisfied"else"violated")
    n <- max(length(left$bits),length(right$bits))
    x <- c(left$bits,integer(n-length(left$bits)))
    y <- c(right$bits,integer(n-length(right$bits)))
    first <- match(TRUE,x!=y)
    if(is.na(first)||x[[first]]>y[[first]])"satisfied"else"violated"
}

sl_m2_structured_bits_local <- function(result,shape) {
    outcome <- result$outcome
    payload <- outcome$payload
    sl_w1b_need(identical(result$status,"Available")&&identical(outcome$status,"Available")&&
        identical(outcome$type$kind,"array")&&sl_c_numeric(outcome$type)&&
        identical(sl_c4_shape(outcome$type),shape)&&identical(payload$shape,as.list(shape))&&
        identical(payload$order,"row-major")&&length(payload$items)==prod(shape),
        "M2_REPRESENTATION","exact finite row-major scientific payload required")
    vapply(payload$items,function(item){
        sl_w1b_need(identical(item$kind,"binary64"),"M2_REPRESENTATION","numeric scientific item required")
        sl_c3_represented_scalar(item$bits,"M2_REPRESENTATION","finite canonical binary64 item required")
    },numeric(1),USE.NAMES=FALSE)
}

sl_m2_admit_ports_local <- function(reg,method,outputs,rounded) {
    procedure <- method$procedure$witness
    estimate <- outputs[[procedure$estimate]]
    se <- outputs[[procedure$se]]
    association <- sl_d_relation(reg,"se_association",estimate$record$role,se$record$role)
    represented <- function(receipt){
        row <- receipt$record
        if(row$status!="Available"){
            reason <- if(row$status=="Diagnostic")row$result$outcome$code else row$result$outcome$reasons[[1L]]$code
            return(list(status="Withheld",reason=reason,membership="unavailable"))
        }
        t <- row$role$carrier
        shape <- sl_c4_shape(t)
        x <- sl_m2_structured_bits_local(row$result,shape)
        if(t$domain=="PSD"){
            membership <- sl_m2_psd2_local(x,shape)
            if(membership!="satisfied")
                return(list(status="Withheld",reason="PSD_MEMBERSHIP_VIOLATION",membership=membership))
        }
        if(t$domain=="NonnegativeReal"){
            if(any(x<0))return(list(status="Withheld",reason="SE_NEGATIVE",membership="violated"))
            if(rounded&&any(x==0))
                return(list(status="Withheld",reason="UNRESOLVED_ZERO_SE",membership="satisfied"))
        }
        list(status="Admitted",reason=NULL,membership="satisfied")
    }
    point <- represented(estimate)
    lapply(outputs,function(receipt){
        row <- receipt$record
        is_se <- identical(row$role$role,"StandardError")
        disposition <- if(is_se)represented(receipt)else point
        if(is_se&&point$status!="Admitted"&&disposition$status=="Admitted"){
            disposition$status <- "Withheld"
            disposition$reason <- "ESTIMATOR_ASSOCIATION_UNAVAILABLE"
        }
        c(list(role=row$role,port=row$port,unit=row$unit,represented_status=row$status,
            output_sha256=receipt$sha256,estimate_sha256=if(is_se)estimate$sha256 else NULL,
            association=if(is_se)association else NULL,axes=procedure$axes,
            scope="registered_represented_procedure",ideal_law_exactness=FALSE),disposition)
    })
}
