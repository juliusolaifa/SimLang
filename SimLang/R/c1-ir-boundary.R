# C1.6C: normalized contract authority and source-bound internal handoff.
# Not a security boundary or a new interpreter.
sl_c16c_authority <- function() list(
    schema="SimLang-C1.6C-authority-v0.1",normalized_contract="ir.rho",
    source_custody="unelaborated_syntax_only",
    intermediate_registries="construction_only",
    projections="conditional_static_receipts_not_independent_contracts",
    fallback=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)

sl_c16c_boundary <- function(candidate,m1=FALSE,m2=FALSE,rc1=FALSE,rc2=FALSE) {
    need<-sl_c12a_need
    need(identical(candidate$schema,if(rc2)"SimLang-RC2-static-v1"else if(rc1)"SimLang-RC1-static-v1"else if(m2)"SimLang-M2-static-v1"else if(m1)"SimLang-M1-static-v1"else"SimLang-C1.6A-static-v0.1")&&
         identical(candidate$authority,sl_c16c_authority()),
         "IR_AUTHORITY","normalized candidate authority required")
    ir<-candidate$ir;reg<-ir$rho;sk<-ir$s
    need(identical(names(ir),c("v","s","rho","B"))&&identical(ir$v,"0.1")&&
         identical(names(ir$B),c("A","D","G","T","M","E","R")),
         "IR_AUTHORITY","normalized seven-role root required")
    sl_reg_check(reg)
    roles<-c(A="aim",D="design",G="generator",T="target",M="method",E="evaluation",R="replication")
    root<-sl_reg_get(reg,sk,"study")
    need(identical(root$payload$responsibilities,sl_i3_canonical(ir$B)),
         "IR_AUTHORITY","root responsibility references differ")
    for(n in names(roles))for(key in ir$B[[n]])sl_reg_get(reg,key,roles[[n]])
    idx<-candidate$source_custody$syntax_index
    need(identical(idx$schema,"SimLang-I3A-index-v0.1")&&
         identical(idx$status,"unelaborated")&&identical(idx$runnable,FALSE),
         "IR_CUSTODY","unelaborated source inventory required")
    sl_reg_check(idx$registry)
    for(key in c(list(sk),unlist(ir$B,recursive=FALSE,use.names=FALSE)))
        sl_reg_get(idx$registry,key)
    for(key in ir$B$T)sl_d_target_get(reg,key)
    need(identical(candidate$runnable,FALSE)&&identical(candidate$dispatch_authorized,FALSE)&&
         identical(candidate$scientific_admission,FALSE)&&identical(candidate$authorization_granted,FALSE),
         "IR_READINESS","static candidate cannot authorize execution or admission")
    a<-candidate$computational
    need(identical(a$scope,sl_key_token(sk))&&identical(a,sl_e_analyze(a$graph)),
         "IR_GRAPH","graph analysis or scope differs")
    for(node in a$graph$nodes){
        sl_reg_get(reg,node$contract)
        if(!is.null(node$consumer))sl_reg_get(reg,node$consumer)
    }
    pol<-candidate$policy
    rebuilt<-sl_d_policy(reg,sk,unname(pol$sources),unname(pol$consumers))
    for(grant in pol$grants)
        rebuilt<-sl_d_grant(rebuilt,grant$source,grant$consumer,grant$mode,grant$reason)
    need(identical(pol,rebuilt),"IR_POLICY","policy differs from final registry reconstruction")
    for(n in names(candidate$access)){
        z<-candidate$access[[n]]
        need(n %in% names(a$graph$nodes),"IR_ACCESS","unknown access node")
        if(!is.null(z$access)){
            ac<-sl_d_access(pol,a$graph$nodes[[n]]$consumer,z$information)
            need(identical(ac,z$access)&&identical(ac$status,z$status),
                 "IR_ACCESS","access receipt differs from declared policy")
        }
    }
    v<-candidate$validation
    for(r in v$requirements){
        sl_reg_get(reg,r$contract)
        need(identical(r$scope,sl_key_token(sk)),"IR_VALIDATION","requirement outside normalized root")
    }
    pre<-sl_e_gate(sl_key_token(sk),"execution_readiness","preflight",v$requirements,v$mechanical_evidence)
    full<-sl_e_gate(sl_key_token(sk),"execution_readiness","report_policy",v$requirements,v$mechanical_evidence)
    need(identical(pre,v$preflight)&&identical(full,v$full_gate)&&
         identical(pre$status,"blocked")&&identical(full$status,"blocked"),
         "IR_VALIDATION","static readiness receipts must remain blocked and replayable")
    for(sid in names(candidate$scenarios)){
        z<-candidate$scenarios[[sid]]
        need(identical(z$id,sid),"IR_SCENARIO","scenario projection identity differs")
        for(instance in z$instances){
            sl_d_instance_check(reg,instance)
            need(identical(instance$scope$scenario,sid),"IR_SCENARIO","target instance outside scenario")
        }
        for(method in z$methods){
            mr<-sl_reg_get(reg,method$owner,"method")$payload
            for(n in names(method$ports)){
                port<-method$ports[[n]]
                need(n %in% names(mr$ports)&&
                     identical(sl_key_token(port$target),sl_key_token(mr$ports[[n]]$target)),
                     "IR_PORT","scenario port differs from normalized contract")
                sl_d_role_check(reg,port$role)
                need(identical(sl_key_token(port$role$qualifiers$port$producer),sl_key_token(method$owner))&&
                     identical(port$role$qualifiers$port$output,n)&&
                     identical(port$role$identity,z$instances[[sl_key_token(port$target)]])&&
                     identical(port$admitted,FALSE)&&is.null(port$value),
                     "IR_PORT","port projection identity or admission differs")
            }
        }
        for(e in z$evaluations)if(!is.null(e$estimate)){
            sl_d_role_check(reg,e$estimate);sl_d_role_check(reg,e$truth)
            need(identical(e$reference_admitted,FALSE)&&identical(e$aggregation_authorized,FALSE)&&is.null(e$value),
                 "IR_EVALUATION","static evaluation cannot admit evidence")
        }
    }
    invisible(TRUE)
}
# Full source replay is the integrity boundary, not a mutable metadata flag.
sl_c16c_verified_ir <- function(candidate,source,profile,namespace,revision,study,max_rows=256L) {
    sl_c12a_need(identical(candidate$schema,"SimLang-C1.6A-static-v0.1")&&
        identical(candidate$authority,sl_c16c_authority()),"IR_AUTHORITY",
        "normalized common candidate required; syntax or legacy registry is not a substitute")
    sl_c16a_check(candidate,source,profile,namespace,revision,study,max_rows)
    candidate$ir
}
