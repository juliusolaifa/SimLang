# I3C: portable registered operation signatures; no numerical realizations.
sl_c_fail <- function(code,message) stop(structure(list(message=message,call=NULL,code=code),class=c('simlang_expression_error','error','condition')))
sl_c_contract <- function(id,form,rule,parameters=list(),domains=list(),metadata=list()) {
  sl_i3_canonical(list(id=id,revision='r1',form=form,rule=rule,parameters=parameters,domains=domains,metadata=metadata,
    realization='unqualified',disposition=list(domain='diagnostic_at_applicable_stage',numeric='unqualified_backend_contract',unsupported='withhold_realization',integrity='withhold_affected_claims')))
}
sl_c_catalog <- function() {
  out<-list(); add<-function(id,form,rule,parameters=list(),domains=list(),metadata=list()) {
    c<-sl_c_contract(id,form,rule,parameters,domains,metadata);out[[sl_i3_path(form,id)]]<<-c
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
  law('IndependentPoisson','rate','NonnegativeVector','natural_vector','independent_nonidentical',support='nonnegative_integer_vector')
  law('PointMass','x','AdmittedCarrier','input_carrier',support='singleton')
  for(op in c('sum','product','expectation','probability','integrate','argmin','argmax')) add(op,'binder','binder',list('body','over',if(op %in% c('expectation','probability'))'law' else 'domain'))
  out
}
sl_c_lookup <- function(catalog,form,id) {
  k<-sl_i3_path(form,id);if(!k %in% names(catalog))sl_c_fail('UNKNOWN_OPERATION',paste('unregistered',form,id));catalog[[k]]
}
sl_c_registry <- function() {
  r<-sl_registry('SimLang-I3C-operations');for(c in sl_c_catalog()) r<-sl_reg_add(r,sl_record(sl_key('operation',sl_i3_path(c$form,c$id),c$revision),c));r
}
