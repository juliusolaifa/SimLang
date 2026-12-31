history_meter <- new.env()
history_meter$calls <- 0L
history_meter$fits <- 0L
history_meter$rc4 <- identical(commandArgs(TRUE)[[3L]],"preflight")
suppressMessages(trace("sl_w3d3_fit_local",where=asNamespace("SimLang"),print=FALSE,
    tracer=quote({
        history_meter$calls <- history_meter$calls+1L
        stopifnot(history_meter$calls<=if(history_meter$rc4)2L else 9L)
        answer <- get("sl_rc2_adapter_registry_local",asNamespace("SimLang"))()
        registered <- any(vapply(answer,identical,logical(1),entry))
        valid_response <- if(entry$id!="stats::glm")TRUE else
            if(identical(entry$family,"binomial"))all(y%in%c(0,1))else
                all(y>=0&y<=4096&y==floor(y))
        if(registered&&valid_response&&qr(cbind(1,x),tol=1e-7)$rank==2L)
            history_meter$fits <- history_meter$fits+1L
        stopifnot(history_meter$fits<=if(history_meter$rc4)0L else 5L)
        cat("Historical boundary calls",history_meter$calls,
            "host call path attempts",history_meter$fits,"\n")
    })))
finish_historical_meter <- function(){
    stopifnot(history_meter$calls==if(history_meter$rc4)2L else 9L,
        history_meter$fits==if(history_meter$rc4)0L else 5L)
    write.table(data.frame(historical_boundary_calls=history_meter$calls,
        historical_host_attempts=history_meter$fits,independent_fits=0L,scientific_units=0L,primitive_transitions=0L),
        "historical-fit-accounting.tsv",sep="\t",row.names=FALSE)
}
