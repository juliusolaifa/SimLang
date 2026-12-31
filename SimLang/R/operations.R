# I3C: portable registered operation signatures; no numerical realizations.
sl_c_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c('simlang_expression_error','error','condition')))
sl_c_contract <- function(id,form,rule,parameters=list(),domains=list(),metadata=list()) {
  sl_i3_canonical(list(id=id,revision='r1',form=form,rule=rule,parameters=parameters,domains=domains,metadata=metadata,
    realization='unqualified',disposition=list(domain='diagnostic_at_applicable_stage',numeric='unqualified_backend_contract',unsupported='withhold_realization',integrity='withhold_affected_claims')))
}
# The canonical declaration constructor is shared by all static projections.
# Profile selection changes discovery visibility, never numerical dispatch.
sl_c2_catalog <- function(profile="canonical") {
  if(!is.character(profile)||length(profile)!=1L||is.na(profile)||
     !profile %in% c("canonical","I3C","W1C","common_probability"))
    sl_c_fail("CATALOG_PROFILE","exact registered catalog profile required")
  out<-list(); add<-function(id,form,rule,parameters=list(),domains=list(),metadata=list()) {
    k<-sl_i3_path(form,id)
    if(k %in% names(out))sl_c_fail("CATALOG_COLLISION",id)
    c<-sl_c_contract(id,form,rule,parameters,domains,metadata);out[[k]]<<-c
  }
  for(op in c('+','-','*','/','^'))add(op,'binary','elementwise',list('left','right'))
  add('@','binary','matmul',list('left','right'))
  add('index','postfix','index',list('object','selectors'))
  for(op in c('<','<=','>','>=','==','!='))add(op,'binary','comparison',list('left','right'))
  for(op in c('and','or'))add(op,'binary','short_circuit',list('left','right'))
  for(op in c('+','-','not'))add(op,'unary',if(op=='not')'boolean' else 'sign',list('operand'))
  for(op in c('sqrt','log','exp','abs'))add(op,'call','unary_numeric',list('x'))
  for(op in c('sum','product','mean'))add(op,'call','reduction',list('x'))
  for(op in c('transpose','trace','det','inverse','norm','indices','vector','matrix'))add(op,'call',op,list('x'))
  add('zero','call','zero',list('n'))
  if(profile=='common_probability')add('identity','call','identity',list('n'),list('PositiveInteger'))
  # Distribution metadata contains a mathematical contract, not R parameter names.
  law<-function(id,pars,domains,sample,dependence='single',support='as_sample_domain')add(id,'call','distribution',as.list(pars),as.list(domains),list(sample=sample,dependence=dependence,support=support))
  law('Normal',c('mean','variance'),c('Real','PositiveReal'),'Real',support='real_line')
  law('StudentT','df','PositiveReal','Real',support='real_line')
  law('Bernoulli','p','Probability','Natural',support='zero_or_one')
  law('Binomial',c('n','p'),c('Natural','Probability'),'Natural',support='integers_zero_through_n')
  law('Poisson','rate','NonnegativeReal','Natural',support='nonnegative_integers')
  law('Uniform',c('a','b'),c('Real','Real'),'Real',support='interval_a_b')
  law('Gamma',c('shape','rate'),c('PositiveReal','PositiveReal'),'PositiveReal',support='positive_real_line')
  law('Exponential','rate','PositiveReal','NonnegativeReal',support='nonnegative_real_line')
  law('MVNormal',c('mean','covariance'),c('RealVector','PSDMatrix'),'mean_shape',support='affine_covariance_support')
  if(profile=='common_probability'){
    law('IndependentNormal',c('mean','variance'),c('RealVector','PositiveReal'),'mean_shape','independent_nonidentical')
    law('IndependentRows',c('model','mean','variance'),c('PositiveInteger','RealVector','PositiveReal'),'row_shape','independent_nonidentical')
    add('repeat_blocks','call','repeat_blocks',list('n','left','right'))
  }
  law('IndependentPoisson','rate','NonnegativeVector','natural_vector','independent_nonidentical',support='nonnegative_integer_vector')
  law('PointMass','x','AdmittedCarrier','input_carrier',support='singleton')
  for(op in c('sum','product','expectation','probability','integrate','argmin','argmax')) add(op,'binder','binder',list('body','over',if(op %in% c('expectation','probability'))'law' else 'domain'))
  # The three inherited W1C contracts retain the same exact r1 signatures.
  if(profile!="I3C"){
    add('sd','call','w1c_sample_sd',list('x'),list('RealVector'),
        list(result='NonnegativeReal',minimum_count=2L,divisor='n_minus_one'))
    add('quantile','call','w1c_quantile',list('D','p'),list('ScalarOrderedDistribution','InteriorProbability'),
        list(result='Real',definition='lower_generalized_inverse',scoped_laws=list('Normal','StudentT'),endpoint_policy='outside_finite_real_profile'))
    add('interval','call','w1c_interval',list('a','b'),list('Real','Real'),
        list(result='SetOfReal',representation='closed_interval',order='lower_le_upper',scientific_admission='not_established'))
  }
  out
}
# Closed RC2S additions. Contract IDs are separate from source spellings.
sl_c2_rc2s_signatures <- function() {
  continuous <- c("Normal","StudentT","Uniform","Exponential")
  atomic <- c("Bernoulli","Binomial","Poisson","PointMass")
  scalar <- c(continuous,atomic)
  contract <- function(id,callable,operation,parameters,domains,result,laws=character(),measure=NULL) {
    sl_c_contract(id,"call","rc2s",as.list(parameters),as.list(domains),
      list(callable=callable,operation=operation,result=result,laws=as.list(laws),measure=measure))
  }
  signatures <- list(
    contract("density","density","density",c("D","x"),c("ContinuousLaw","LawQuery"),"NonnegativeReal",
      c(continuous,"MVNormal"),"full_dimensional_lebesgue"),
    contract("mass","mass","mass",c("D","x"),c("AtomicLaw","Real"),"Probability",atomic,"counting_on_atoms"),
    contract("cdf","cdf","cdf",c("D","x"),c("OrderedScalarLaw","Real"),"Probability",scalar),
    contract("population_mean","mean","mean","x","SupportedLaw","LawMean",c(scalar,"MVNormal")),
    contract("sample_variance","variance","sample_variance","x","RealVector","NonnegativeReal"),
    contract("population_variance","variance","variance","x","OrderedScalarLaw","NonnegativeReal",scalar),
    contract("covariance","covariance","covariance","D","MVNormalLaw","LawCovariance","MVNormal"),
    contract("solve","solve","solve",c("A","b"),c("RealSquareMatrix","RealVector"),"SolutionVector")
  )
  setNames(signatures,vapply(signatures,function(s)sl_i3_path(s$form,s$id),character(1)))
}
sl_c2_rc2s_named <- function(catalog,name) {
  signatures <- attr(catalog,"rc2s")
  Filter(function(s)identical(s$metadata$callable,name),signatures)
}
sl_c_catalog <- function() sl_c2_catalog("I3C")
sl_c_lookup <- function(catalog,form,id) {
  k<-sl_i3_path(form,id);if(!k %in% names(catalog))sl_c_fail('UNKNOWN_OPERATION',paste('unregistered',form,id));catalog[[k]]
}
sl_c2_registry <- function(profile="canonical") {
  r<-sl_registry('SimLang-I3C-operations')
  for(c in sl_c2_catalog(profile))r<-sl_reg_add(r,sl_record(sl_key('operation',sl_i3_path(c$form,c$id),c$revision),c))
  r
}
sl_c_registry <- function() sl_c2_registry("I3C")

# Exact revision lookup: no fallback from an unavailable revision or profile.
sl_c2_lookup <- function(form,id,revision,profile="canonical") {
  c<-sl_c_lookup(sl_c2_catalog(profile),form,id)
  if(!identical(c$revision,revision))sl_c_fail("OPERATION_REVISION","exact operation revision required")
  c
}

# This is a read-only discovery projection, not a numerical capability grant.
# Backend registrations are inherited records, not a general applicability proof.
sl_c2_discover <- function(profile="canonical") {
  cat<-sl_c2_catalog(profile)
  views<-list(scalar=sl_b4_catalog(cat),array=sl_c4_catalog(cat),statistical=sl_d4_catalog(cat))
  for(v in views)for(k in names(v)){
    c<-cat[[k]]
    if(is.null(c)||!identical(v[[k]]$signature,c)||
       !identical(v[[k]]$key,sl_i3_canonical(sl_key('operation',k,c$revision))))
      sl_c_fail("CONTRACT_REVISION","backend registration differs from canonical signature")
  }
  entries<-lapply(names(cat),function(k){
    c<-cat[[k]]
    members<-names(views)[vapply(views,function(v)k %in% names(v),logical(1))]
    extension<-!k %in% names(sl_c_catalog())
    list(key=sl_key('operation',k,c$revision),
         signature_profiles=if(extension)list("W1C","canonical")else list("I3C","W1C","canonical"),
         inherited_backend_views=as.list(members),
         legacy_w1c_entry=if(extension)switch(c$id,sd="sl_w1c_sd",quantile="sl_w1c_quantile",interval="sl_w1c4_core")else NULL,
         applicability="requires_operation_specific_validation",
         realization_authorized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
  })
  names(entries)<-names(cat)
  list(schema="SimLang-C2.1-operation-discovery-v0.1",profile=profile,
       registry=sl_c2_registry(profile),entries=entries,
       realization_authorized=FALSE,scientific_admission=FALSE,dispatch_authorized=FALSE)
}
