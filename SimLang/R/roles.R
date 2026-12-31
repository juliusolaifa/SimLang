# I3D: scoped scientific role contracts. No realization or proof of calibration.
sl_d_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c('simlang_scientific_error','error','condition')))
sl_d_choice <- function(x,choices,code) {x<-sl_i3_id(x);if(!x %in% choices)sl_d_fail(code,'unsupported choice');x}
sl_d_map <- function(x) {if(!is.list(x)||(length(x)&&is.null(names(x))))sl_d_fail('MAP','named map required');sl_i3_canonical(x)}
sl_d_exact <- function(r,k,kinds) {k<-sl_key_check(k);if(!k$kind %in% kinds)sl_d_fail('KEY_KIND','incompatible contract kind');sl_reg_get(r,k)$key}
sl_d_role_classes <- list(Truth=c('estimand','predictive'),Estimate='estimand',StandardError='estimand',ConfidenceSet='estimand',CredibleSet='estimand',Posterior='estimand',Prediction='predictive',PredictionSet='predictive',PredictiveDistribution='predictive',PValue='hypothesis',TestDecision='hypothesis')
sl_d_role_class <- function(role,class) {if(!role %in% names(sl_d_role_classes))sl_d_fail('ROLE','unsupported introduction role');if(!class %in% sl_d_role_classes[[role]])sl_d_fail('ROLE_TARGET','role incompatible with target class');invisible(TRUE)}
sl_d_numeric_scalar <- function(t) identical(t$kind,'scalar')&&t$domain %in% setdiff(sl_b_domains,'Boolean')
sl_d_scalar_type <- function(t) {if(!identical(t$kind,'scalar')||!t$domain %in% sl_b_domains||!identical(t$carrier,'scalar')||length(t$dimensions))sl_d_fail('CARRIER','only scalar target/context carriers qualified here');sl_c_type(t$domain)}
sl_d_same_carrier <- function(a,b) identical(sl_d_scalar_type(a),sl_d_scalar_type(b))
# Structured estimand extension: finite sets of positive integer indices.
# Keep the original scalar contracts and all other structured roles unchanged.
sl_d_index_set <- function(t) identical(t,sl_d_set_type(sl_c_type('PositiveInteger')))
# C7.6E3A: resolved vector/matrix carrier contracts, using the common
# mathematical type representation. Only normalized fixed extents here;
# source-dependent dimension resolution is a separate elaboration step.
sl_d_fixed_array_type <- function(t) {
  sl_i3_fields(t,c('kind','carrier','domain','dimensions'))
  if(!identical(t$kind,'array')||!identical(t$carrier,'array')||
      !is.character(t$domain)||length(t$domain)!=1L||is.na(t$domain)||
      !t$domain %in% c(setdiff(sl_b_domains,c('Boolean','Probability')),'Symmetric','PSD','PD','Simplex')||
      !is.list(t$dimensions)||!is.null(names(t$dimensions))||!length(t$dimensions)%in%c(1L,2L))
    sl_d_fail('CARRIER','resolved numeric vector or matrix carrier required')
  shape<-vapply(t$dimensions,function(d){
    sl_i3_fields(d,c('expression','dependencies','positive','status','value'))
    if(!identical(d$status,'satisfied')||!is.integer(d$value)||length(d$value)!=1L||
        is.na(d$value)||d$value<0L||
        !identical(sl_i3_canonical(d),sl_i3_canonical(sl_c_dim(d$value))))
      sl_d_fail('CARRIER_DIMENSION','canonical fixed exact extent required')
    d$value
  },integer(1))
  if(t$domain %in% c('Symmetric','PSD','PD')&&
      (length(shape)!=2L||shape[[1L]]!=shape[[2L]]||shape[[1L]]==0L))
    sl_d_fail('CARRIER_DIMENSION','positive square matrix extent required')
  if(t$domain=='Simplex'&&(length(shape)!=1L||shape[[1L]]==0L))
    sl_d_fail('CARRIER_DIMENSION','positive simplex vector extent required')
  sl_c_type(t$domain,lapply(shape,sl_c_dim))
}
sl_d_array_shape <- function(t) lapply(sl_d_fixed_array_type(t)$dimensions,function(d)d$value)
# E3B: retain canonical dimension expressions in the immutable target
# contract; resolve only against the exact relevant context of an instance.
sl_d_target_array_type <- function(t,schema,context=NULL){
  if(all(vapply(t$dimensions,function(d)identical(d$status,'satisfied'),logical(1))))
    return(sl_d_fixed_array_type(t))
  sl_i3_fields(t,c('kind','carrier','domain','dimensions'))
  if(!identical(t$kind,'array')||!identical(t$carrier,'array')||
      !is.list(t$dimensions)||!is.null(names(t$dimensions))||!length(t$dimensions)%in%c(1L,2L))
    sl_d_fail('CARRIER_DIMENSION','explicit dependent vector or matrix dimension rule required')
  env<-lapply(names(schema),function(n)sl_b_dim_binding(schema[[n]]$domain,
      if(is.null(context))NULL else context[[n]],TRUE))
  names(env)<-names(schema)
  ds<-lapply(t$dimensions,function(d){
    sl_i3_fields(d,c('expression','dependencies','positive','status','value'))
    if(!identical(d$status,'unresolved')||!is.null(d$value)||is.null(d$expression))
      sl_d_fail('CARRIER_DIMENSION','canonical inventory dimension expression required')
    z<-sl_b_dimension(d$expression,env,d$positive)
    expected<-z;expected$status<-'unresolved';expected$value<-NULL
    # Retain the NULL field rather than removing it from the map.
    expected['value']<-list(NULL)
    if(!identical(sl_i3_canonical(d),sl_i3_canonical(expected)))
      sl_d_fail('CARRIER_DIMENSION','dimension dependency identity differs')
    if(!is.null(context)&&!identical(z$status,'satisfied'))
      sl_d_fail('CARRIER_DIMENSION','instance extent unresolved')
    z
  })
  if(is.null(context)){
    if(!length(unlist(lapply(t$dimensions,function(d)d$dependencies),use.names=FALSE)))
      sl_d_fail('CARRIER_DIMENSION','dependent carrier requires explicit context dependency')
    # Validate the domain/rank/square structure with a representative shape.
    if(t$domain %in% c('PSD','PD','Symmetric')&&
        (length(t$dimensions)!=2L||!identical(t$dimensions[[1L]],t$dimensions[[2L]])))
      sl_d_fail('CARRIER_DIMENSION','square cone dimension rule required')
    sl_d_fixed_array_type(sl_c_type(t$domain,lapply(t$dimensions,function(d)sl_c_dim(1L))))
    return(sl_i3_canonical(t))
  }
  sl_d_fixed_array_type(sl_c_type(t$domain,lapply(ds,function(d)sl_c_dim(d$value))))
}
sl_d_context_values <- function(i) lapply(i$context,function(x){
  if(identical(x$kind,'boolean'))sl_b_scalar(x$value) else if(identical(x$kind,'decimal')){
    z<-x$exact;sl_b_scalar(paste0(if(z$sign<0L)'-'else'',z$digits,'e',z$exponent))
  }else sl_d_fail('CONTEXT','unsupported normalized context')
})
sl_d_target_contract <- function(class,carrier,definition,context_schema,scope_kind,scale,coordinates,horizon=NULL) {
  class<-sl_d_choice(class,c('estimand','hypothesis','predictive'),'TARGET_CLASS')
  structured<-class=='estimand'&&sl_d_index_set(carrier)
  array<-class=='estimand'&&identical(carrier$kind,'array')
  if(array)carrier<-sl_d_target_array_type(carrier,lapply(sl_d_map(context_schema),sl_d_scalar_type))else if(!structured)carrier<-sl_d_scalar_type(carrier)
  if(class=='hypothesis'&&carrier$domain!='Boolean')sl_d_fail('TARGET_CARRIER','hypothesis predicate must have Boolean carrier')
  if(class!='hypothesis'&&!structured&&!array&&!sl_d_numeric_scalar(carrier))sl_d_fail('TARGET_CARRIER','initial target profile is numeric scalar')
  if(!is.list(definition)||!length(definition))sl_d_fail('DEFINITION','explicit immutable definition required')
  scope_kind<-sl_d_choice(scope_kind,c('scenario','unit'),'SCOPE');if(class=='predictive'&&(is.null(horizon)||scope_kind!='unit'))sl_d_fail('PREDICTION_SCOPE','initial predictive target requires unit and horizon')
  if(class!='predictive'&&!is.null(horizon))sl_d_fail('HORIZON','horizon only for predictive target in this profile')
  schema<-sl_d_map(context_schema);schema<-lapply(schema,sl_d_scalar_type)
  sl_i3_canonical(list(schema='SimLang-I3D-target-v0.1',class=class,carrier=carrier,definition=definition,context_schema=schema,scope_kind=scope_kind,scale=sl_i3_id(scale),coordinates=sl_i3_id(coordinates),horizon=if(is.null(horizon))NULL else sl_i3_id(horizon)))
}
sl_d_target_get <- function(r,k) {p<-sl_reg_get(r,k,'target')$payload;if(!identical(p$schema,'SimLang-I3D-target-v0.1'))sl_d_fail('TARGET_UNELABORATED','syntax inventory is not an admitted target contract');p}
sl_d_scope <- function(study,scenario,unit=NULL) list(study=sl_key_check(study),scenario=sl_i3_id(scenario),unit=if(is.null(unit))NULL else sl_i3_id(unit))
sl_d_instance <- function(r,k,context,scope) {
  p<-sl_d_target_get(r,k);sl_i3_fields(scope,c('study','scenario','unit'));sl_d_exact(r,scope$study,'study');scope<-sl_d_scope(scope$study,scope$scenario,scope$unit)
  if((p$scope_kind=='scenario'&&!is.null(scope$unit))||(p$scope_kind=='unit'&&is.null(scope$unit)))sl_d_fail('SCOPE','scope does not match target contract')
  if(!is.list(context)||(length(context)&&is.null(names(context)))||anyDuplicated(names(context)))sl_d_fail('CONTEXT','unique named context required');if(!setequal(names(context),names(p$context_schema)))sl_d_fail('CONTEXT','context fields must match declared relevant context')
  normalized<-lapply(names(p$context_schema),function(n){v<-context[[n]];m<-sl_b_membership(p$context_schema[[n]],v);if(m$status!='satisfied')sl_d_fail('CONTEXT_MEMBERSHIP','context must have admitted exact scalar representation');if(v$kind=='boolean')list(kind='boolean',value=v$value)else list(kind='decimal',exact=v$exact)})
  names(normalized)<-names(p$context_schema);if(!length(normalized))normalized<-list()
  if(identical(p$carrier$kind,'array'))sl_d_target_array_type(p$carrier,p$context_schema,context)
  sl_i3_canonical(sl_target_identity(r,k,normalized,scope))
}
# Recheck structural identity against exact registry contract; normalized values
# constructed by sl_d_instance are premises, not signed or durable attestations.
sl_d_instance_check <- function(r,i) {
  sl_i3_fields(i,c('lineage','key','context','scope'));if(!identical(i$lineage,r$lineage))sl_d_fail('LINEAGE','target lineage mismatch');p<-sl_d_target_get(r,i$key)
  v<-lapply(i$context,function(x){if(identical(x$kind,'boolean'))sl_b_scalar(x$value)else if(identical(x$kind,'decimal')){z<-x$exact;sl_b_scalar(paste0(if(z$sign<0L)'-'else'',z$digits,'e',z$exponent))}else sl_d_fail('CONTEXT','unsupported normalized context')})
  if(!identical(i,sl_d_instance(r,i$key,v,i$scope)))sl_d_fail('IDENTITY','noncanonical target instance');p
}
sl_d_level <- function(x) {z<-sl_b_scalar(x);if(sl_b_scalar_check('Probability',z)$status!='satisfied'||z$exact$sign==0L||identical(z$exact,list(sign=1L,digits='1',exponent=0L)))sl_d_fail('LEVEL','level must be strictly between zero and one');z$exact}
sl_d_level_literal <- function(z) paste0(if(z$sign<0L)'-'else'',z$digits,'e',z$exponent)
sl_d_port <- function(r,producer,output) list(producer=sl_d_exact(r,producer,c('method','operation','external','evaluation','generator')),output=sl_i3_id(output))
sl_d_qualifiers <- function(r,role,q,p) {
  common<-switch(role,Truth=character(),Estimate=c('port','scale','coordinates'),StandardError=c('port','estimator','scale','coordinates'),ConfidenceSet=c('port','procedure','level','representation','scale','coordinates'),CredibleSet=c('port','procedure','level','representation','scale','coordinates'),Posterior=c('port','procedure','conditioning','representation'),Prediction=c('port','horizon','scale','coordinates'),PredictionSet=c('port','procedure','level','representation','horizon','scale','coordinates'),PredictiveDistribution=c('port','procedure','conditioning','representation','horizon'),PValue=c('port','test','convention'),TestDecision=c('port','test','level','rule','boundary'))
  if(!length(common)){if(length(q))sl_d_fail('QUALIFIER','unexpected qualifiers');return(list())}
  estimated<-q$estimated
  if(!is.null(estimated)){
    if(role!="StandardError"||(!identical(estimated,list("intercept"))&&
        !identical(estimated,list("intercept","slope"))))sl_d_fail("SE_AXES","registered regression axes required")
    q$estimated<-NULL
  }
  sl_i3_fields(q,common)
  for(n in common) {
    if(n %in% c('port','estimator')) {x<-q[[n]];sl_i3_fields(x,c('producer','output'));q[[n]]<-sl_d_port(r,x$producer,x$output)}
    else if(n %in% c('procedure','test'))q[[n]]<-sl_d_exact(r,q[[n]],c('method','operation','external'))
    else if(n=='level')q[[n]]<-sl_d_level(q[[n]])
    else q[[n]]<-sl_i3_id(q[[n]])
  }
  for(n in intersect(c('scale','coordinates','horizon'),common))if(!identical(q[[n]],p[[n]]))sl_d_fail('QUALIFIER_ALIGNMENT',paste('misaligned',n))
  if(role %in% c('ConfidenceSet','CredibleSet','PredictionSet')&&!q$representation %in% c('finite_set','closed_interval'))sl_d_fail('SET_REPRESENTATION','unsupported set representation')
  if(role %in% c('Posterior','PredictiveDistribution')&&!identical(q$representation,'registered_law'))sl_d_fail('LAW_REPRESENTATION','explicit law representation required')
  if(role=='TestDecision'&&!q$boundary %in% c('reject_on_equality','retain_on_equality'))sl_d_fail('BOUNDARY','explicit tie convention required')
  if(!is.null(estimated))q$estimated<-estimated
  sl_i3_canonical(q)
}
sl_d_set_type <- function(t) sl_i3_canonical(list(kind='set',carrier='set',domain='Set',element=sl_d_scalar_type(t)))
sl_d_law_type <- function(t) sl_i3_canonical(list(kind='scientific_law',carrier='descriptor',domain='Distribution',sample=sl_d_scalar_type(t)))
sl_d_role <- function(r,role,identity,carrier,qualifiers=list()) {
  role<-sl_i3_id(role);p<-sl_d_instance_check(r,identity);sl_d_role_class(role,p$class);q<-sl_d_qualifiers(r,role,qualifiers,p)
  if(sl_d_index_set(p$carrier)){
    if(!role %in% c('Estimate','Truth')||!identical(carrier,p$carrier))sl_d_fail('ROLE_CARRIER','matching index-set Estimate or Truth required')
  }
  else if(identical(p$carrier$kind,'array')){
    if(role=="StandardError"&&!is.null(q$estimated)){
      if(!identical(sl_d_array_shape(p$carrier),list(2L))||
         !identical(carrier,sl_d_fixed_array_type(sl_c_type("NonnegativeReal",list(sl_c_dim(length(q$estimated)))))))
        sl_d_fail("SE_AXES","estimated coordinate carrier required")
    }else if(role=='StandardError'&&!is.null(p$m2_axes)){
      if(!identical(carrier,sl_m2_se_type_local(p)))sl_d_fail('ROLE_CARRIER','exact declared coordinate SE carrier required')
    }else{
    if(!role %in% c('Estimate','Truth'))sl_d_fail('ROLE_CARRIER','unsupported structured scientific carrier')
    p$carrier<-sl_d_target_array_type(p$carrier,p$context_schema,sl_d_context_values(identity))
    carrier<-sl_d_fixed_array_type(carrier)
    if(!identical(sl_d_array_shape(carrier),sl_d_array_shape(p$carrier))||
        (role=='Truth'&&!identical(carrier,p$carrier)))
      sl_d_fail('ROLE_CARRIER','array shape or truth carrier incompatible with target')
    }
  }
  else if(role %in% c('ConfidenceSet','CredibleSet','PredictionSet')) {if(!identical(carrier,sl_d_set_type(p$carrier)))sl_d_fail('ROLE_CARRIER','explicit matching set carrier required')}
  else if(role %in% c('Posterior','PredictiveDistribution')) {if(!identical(carrier,sl_d_law_type(p$carrier)))sl_d_fail('ROLE_CARRIER','explicit matching probability law carrier required')}
  else {
    carrier<-sl_d_scalar_type(carrier);ok<-switch(role,Truth=sl_d_same_carrier(carrier,p$carrier),Estimate=sl_d_numeric_scalar(carrier),Prediction=sl_d_numeric_scalar(carrier),StandardError=identical(carrier$domain,'NonnegativeReal'),PValue=identical(carrier$domain,'Probability'),TestDecision=identical(carrier$domain,'Boolean'))
    if(!isTRUE(ok))sl_d_fail('ROLE_CARRIER','scientific role carrier incompatible')
  }
  sl_i3_canonical(list(schema='SimLang-I3D-role-v0.1',role=role,identity=identity,carrier=carrier,qualifiers=q,status='scientific_type_candidate',runnable=FALSE))
}
sl_d_role_check <- function(r,x) {
  if(!identical(x$schema,'SimLang-I3D-role-v0.1'))sl_d_fail('ROLE_SCHEMA','scientific role candidate required');q<-x$qualifiers;if(!is.null(q$level))q$level<-sl_d_level_literal(q$level)
  if(!identical(x,sl_d_role(r,x$role,x$identity,x$carrier,q)))sl_d_fail('ROLE_SCHEMA','noncanonical role descriptor');invisible(TRUE)
}
# Explicit constructors only: these inspect representation, not coverage/calibration.
sl_d_set_value <- function(type,value) {
  if(!type$role %in% c('ConfidenceSet','CredibleSet','PredictionSet'))sl_d_fail('ROLE','set role required')
  if(type$qualifiers$representation=='finite_set')return(sl_b_membership(type$carrier,value))
  if(!is.list(value)||!identical(value$kind,'closed_interval'))return(sl_b_no('explicit closed interval required'))
  a<-sl_b_membership(type$carrier$element,value$lower);b<-sl_b_membership(type$carrier$element,value$upper);m<-sl_b_merge(list(a,b));if(m$status!='satisfied')return(m)
  x<-sl_c_rat(value$lower);y<-sl_c_rat(value$upper);if(is.null(x)||is.null(y))return(sl_b_wait('endpoint comparison outside exact rational profile'))
  if(x[1]*y[2]>y[1]*x[2])sl_b_no('reversed interval endpoints')else sl_b_ok('ordered closed interval')
}
sl_d_interval <- function(lower,upper) list(kind='closed_interval',lower=lower,upper=upper)
sl_d_plain_binding <- function(type,value=NULL,authorized=FALSE,capability=NULL) {
  if(identical(type$schema,'SimLang-I3D-role-v0.1')||identical(type$kind,'role_pending'))sl_d_fail('ROLE_ERASURE','explicit scientific operation or declared representation extraction required')
  sl_c_binding(type,value,authorized,capability)
}
# Exact-reference admission is a recorded external premise, never inferred from
# an analytic label or from the availability of a numeric value.
sl_d_reference <- function(r,identity,form,evidence_id,provenance,attributes=list()) {
  sl_d_instance_check(r,identity);form<-sl_d_choice(form,names(sl_c3_reference_profiles()),'REFERENCE_FORM')
  sl_i3_canonical(list(schema='SimLang-I3D-reference-v0.1',identity=identity,form=form,evidence_id=sl_i3_id(evidence_id),provenance=sl_i3_id(provenance),attributes=sl_d_map(attributes),admission='unverified'))
}
sl_d_relation <- function(r,op,a,b,reference=NULL) {
  sl_d_role_check(r,a);sl_d_role_check(r,b);if(!identical(a$identity,b$identity))sl_d_fail('TARGET_ALIGNMENT','scientific identities differ')
  expected<-switch(op,error='Estimate',error_with_reference='Estimate',support_loss='Estimate',covers='ConfidenceSet',se_association='Estimate',sl_d_fail('SCIENTIFIC_OPERATION','unsupported relation'))
  if(a$role!=expected||b$role!=(if(op=='se_association')'StandardError'else'Truth'))sl_d_fail('ROLE_OPERANDS','incompatible role operands')
  if(op=='support_loss'&&!(sl_d_index_set(a$carrier)&&identical(a$carrier,b$carrier)))sl_d_fail('ROLE_CARRIER','aligned index-set operands required')
  array_error<-op=='error'&&identical(a$carrier$kind,'array')&&identical(b$carrier$kind,'array')
  if(array_error){
    if(!identical(sl_d_array_shape(a$carrier),sl_d_array_shape(b$carrier)))
      sl_d_fail('ROLE_CARRIER','aligned exact array shapes required')
  }else if(op %in% c('error','error_with_reference')&&(!sl_d_numeric_scalar(a$carrier)||!sl_d_numeric_scalar(b$carrier)))
    sl_d_fail('ROLE_CARRIER','matching numeric scalar or vector/matrix operands required')
  if(op=='se_association'&&!identical(a$qualifiers$port,b$qualifiers$estimator))sl_d_fail('ESTIMATOR_ALIGNMENT','standard error belongs to another estimator')
  if(op!='se_association'&&(is.null(reference)||!identical(reference$identity,b$identity)))sl_d_fail('REFERENCE_ALIGNMENT','explicit aligned reference required')
  if(op!='se_association'&&(!identical(reference$schema,'SimLang-I3D-reference-v0.1')||!identical(reference$form,if(op=='error_with_reference')'Bounded'else'Exact')||!identical(reference$admission,'unverified')))sl_d_fail('REFERENCE_FORM','exact-reference candidate required; bounded and statistical evaluation deferred')
  out<-list(operation=op,result_role=switch(op,error='Error',error_with_reference='Error',support_loss='SupportLoss',covers='CoverageIndicator',se_association='Association'),identity=a$identity,operands=list(a,b),reference=reference,obligations=if(op=='se_association')list('realized_port_validity')else list('reference_admission','realized_port_validity'),status='scientific_relation_candidate',runnable=FALSE)
  if(array_error){
    sl_c3_reference_check(r,reference,b$identity)
    out$result_carrier<-sl_c_type('Real',lapply(sl_d_array_shape(a$carrier),sl_c_dim))
  }
  sl_i3_canonical(out)
}

# Restricted p-value-to-decision association. No p-value calibration or decision
# evaluation here; matching test, explicit comparator and tie rule are required.
sl_d_test_relation <- function(r,pvalue,decision) {
  sl_d_role_check(r,pvalue);sl_d_role_check(r,decision)
  if(pvalue$role!='PValue'||decision$role!='TestDecision')sl_d_fail('ROLE_OPERANDS','p-value and test decision required')
  if(!identical(pvalue$identity,decision$identity))sl_d_fail('TARGET_ALIGNMENT','hypothesis identities differ')
  if(!identical(pvalue$qualifiers$test,decision$qualifiers$test))sl_d_fail('TEST_ALIGNMENT','test contracts differ')
  q<-decision$qualifiers;expected<-sl_c3_pvalue_boundary(q$rule)
  if(is.null(expected)||!identical(expected,q$boundary))sl_d_fail('DECISION_RULE','explicit compatible p-value comparator and boundary required')
  sl_i3_canonical(list(operation='pvalue_decision_association',identity=pvalue$identity,operands=list(pvalue,decision),obligations=list('test_configuration_admission','realized_port_validity'),status='scientific_relation_candidate',runnable=FALSE))
}

# C3.1: evidence form is not a grant. One reference vocabulary, with the
# original descriptor and exact source-literal outcome kept separate.
sl_c3_reference_profiles <- function(){
  profile<-function(form,requirements){list(form=form,revision='r1',
      required_evidence=requirements,admission_authorized=FALSE,dispatch_authorized=FALSE)}
  list(Exact=profile('Exact','source_bound_exact_value_and_compatible_use'),
       Bounded=profile('Bounded','validated_enclosure_and_compatible_propagation'),
       Approximate=profile('Approximate','method_error_evidence_and_compatible_use'),
       Estimated=profile('Estimated','estimator_uncertainty_and_compatible_use'),
       Unknown=profile('Unknown','no_usable_reference_evidence'))
}
sl_c3_reference_check <- function(r,ref,identity){
  sl_d_instance_check(r,identity)
  sl_i3_fields(ref,c('schema','identity','form','evidence_id','provenance','attributes','admission'))
  if(!identical(ref$identity,identity))sl_d_fail('REFERENCE_ALIGNMENT','reference identity differs')
  if(!identical(ref,sl_d_reference(r,identity,ref$form,ref$evidence_id,ref$provenance,ref$attributes)))
    sl_d_fail('REFERENCE_INTEGRITY','reference differs from canonical unverified descriptor')
  ref
}
sl_c3_reference_discovery <- function(r,ref,identity){
  ref<-sl_c3_reference_check(r,ref,identity)
  list(descriptor=ref,profile=sl_c3_reference_profiles()[[ref$form]],
       disposition=if(ref$form=='Exact')'ExactCandidateNeedsSourceEvidence'else'ReferenceUnavailable',
       scientific_admission=FALSE,dispatch_authorized=FALSE)
}
# Internal common literal check. Callers own source/target/role and custody
# verification; this helper cannot confer scientific admission.
sl_c3_reference_literal <- function(carrier,literal,evidence_id){
  o<-sl_a4_realize(carrier,list(literal),'literal',evidence_id)
  list(outcome=o,exact=identical(o$status,'Available')&&length(o$payload$items)==1L&&
       identical(o$payload$items[[1L]]$relation,'exact'))
}

# C3.4: one represented-scalar check shared by existing inferential routes.
# Do not convert finite binary64 evidence into exact ideal-statistic evidence.
sl_c3_represented_scalar <- function(h,code,message){
  x<-sl_a4_unhex(h)
  sl_w1b_need(is.finite(x)&&identical(sl_a4_hex(x),h),code,message)
  x
}
# Canonical boundary vocabulary for already supported p-value associations.
# No p-value computation or new test decision algorithm is authorized.
sl_c3_pvalue_boundary <- function(rule){
  switch(rule,p_le_alpha='reject_on_equality',p_lt_alpha='retain_on_equality',NULL)
}
sl_c3_inferential_profiles <- function(){
  list(
    p_le_alpha=list(role='TestDecision',boundary=sl_c3_pvalue_boundary('p_le_alpha'),
        scope='association_only',calibration_established=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE),
    p_lt_alpha=list(role='TestDecision',boundary=sl_c3_pvalue_boundary('p_lt_alpha'),
        scope='association_only',calibration_established=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE),
    abs_stat_gt_quantile=list(role='TestDecision',boundary='retain_on_equality',
        scope='represented_binary64_operands_only',calibration_established=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE),
    closed_interval=list(role='ConfidenceSet',boundary='include_both_endpoints',
        scope='represented_binary64_only',calibration_established=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE))
}

# C3.5: shared output-port association. The canonical role remains the
# identity authority. Callers reconstruct expected roles/ports from source
# and own unit, value, replay and scientific-use validation.
sl_c3_output_port_check <- function(reg,expected,actual_role,actual_port,code,message){
  sl_d_role_check(reg,expected)
  sl_w1b_need(!is.null(expected$qualifiers$port)&&
       identical(actual_role,expected)&&identical(actual_port,expected$qualifiers$port),
       code,message)
  invisible(TRUE)
}
sl_c3_output_port_view <- function(reg,expected,receipt,unit){
  sl_c3_output_port_check(reg,expected,receipt$role,receipt$port,
       'OUTPUT_PORT_IDENTITY','exact source role and producer port required')
  sl_w1b_need(identical(receipt$unit,unit),'OUTPUT_PORT_UNIT','exact source-bound unit required')
  sl_w1b_need(is.character(receipt$status)&&length(receipt$status)==1L&&!is.na(receipt$status)&&
       receipt$status %in% c('Available','Unavailable','Blocked','Diagnostic'),
       'OUTPUT_PORT_STATUS','recognized numerical disposition required')
  list(role=expected,port=expected$qualifiers$port,unit=unit,
       numerical_status=receipt$status,scientific_admission=FALSE,dispatch_authorized=FALSE)
}

# Candidate represented-value check; role identity and numeric membership
# are separate. An estimate may inhabit a different same-shape carrier
# from its target. No implicit role erasure, admission or calibration.
sl_c7_structured_role_value_local <- function(reg,role,value){
  sl_d_role_check(reg,role)
  if(!role$role %in% c('Truth','Estimate')||!identical(role$carrier$kind,'array'))
    sl_d_fail('ROLE_CARRIER','structured array Truth or Estimate role required')
  membership<-sl_b_membership(role$carrier,value)
  list(role=role,value=value,membership=membership,
       status=switch(membership$status,satisfied='RepresentedCandidate',violated='InvalidRepresentation',unresolved='UnresolvedRepresentation'),
       scientific_admission=FALSE,reference_admission=FALSE,dispatch_authorized=FALSE)
}

# E3C: conditional componentwise structured error. Reuse the common
# scientific relation and I4C array subtraction; require exact conversion
# and exact element witnesses before claiming a result. Supplied operands
# are not admitted estimates/references; no automatic scalar loss.
sl_c7_structured_error_preview_local <- function(reg,relation,estimate,truth,profile){
  need<-sl_c12a_need
  need(is.list(relation)&&identical(relation$operation,'error')&&length(relation$operands)==2L,
      'STRUCTURED_RELATION','explicit structured error relation required')
  a<-relation$operands[[1L]];b<-relation$operands[[2L]]
  need(identical(relation,sl_d_relation(reg,'error',a,b,relation$reference))&&
      !is.null(relation$result_carrier),'STRUCTURED_RELATION','canonical structured error relation required')
  x<-sl_c7_structured_role_value_local(reg,a,estimate)
  y<-sl_c7_structured_role_value_local(reg,b,truth)
  out<-function(status,calculation=NULL)list(relation=relation,estimate=x,truth=y,status=status,
      calculation=calculation,scientific_admission=FALSE,reference_admission=FALSE,
      aggregation_authorized=FALSE,dispatch_authorized=FALSE)
  if(any(c(x$status,y$status)=='InvalidRepresentation'))return(out('InvalidRepresentation'))
  if(any(c(x$status,y$status)!='RepresentedCandidate'))return(out('UnresolvedRepresentation'))
  t<-relation$result_carrier
  shape<-unlist(sl_d_array_shape(t),use.names=FALSE)
  # Explicit scientific operation authorizes this internal carrier view
  # only after both role memberships have been checked; no role erasure.
  store<-list(A=sl_c4_realize(t,lapply(estimate$items,function(z)z$literal),'literal','estimate_operand',shape),
      B=sl_c4_realize(t,lapply(truth$items,function(z)z$literal),'literal','truth_operand',shape))
  exact<-function(z)identical(z$status,'Available')&&
      all(vapply(z$payload$items,function(i)identical(i$relation,'exact'),logical(1)))
  if(!all(vapply(store,exact,logical(1))))return(out('UnresolvedExactArithmetic'))
  env<-list(A=sl_c4_binding(t,TRUE),B=sl_c4_binding(t,TRUE))
  q<-sl_c4_evaluate('A - B',profile,env,store,'structured_error')
  if(!identical(q$status,'Available')||
      !all(vapply(q$element_exactness,isTRUE,logical(1))))return(out('UnresolvedExactArithmetic',q))
  out('ConditionalExactError',q)
}
