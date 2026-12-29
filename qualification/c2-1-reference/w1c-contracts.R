# W1C1: opt-in static catalog extension. No numerical dispatch.
sl_w1c_catalog <- function() {
    out <- sl_c_catalog()
    add <- function(id, rule, parameters, domains, metadata) {
        k <- sl_i3_path('call', id)
        if (k %in% names(out)) sl_c_fail('CATALOG_COLLISION', id)
        out[[k]] <<- sl_c_contract(id, 'call', rule, as.list(parameters), as.list(domains), metadata)
    }
    add('sd', 'w1c_sample_sd', 'x', 'RealVector',
        list(result='NonnegativeReal', minimum_count=2L, divisor='n_minus_one'))
    add('quantile', 'w1c_quantile', c('D','p'), c('ScalarOrderedDistribution','InteriorProbability'),
        list(result='Real', definition='lower_generalized_inverse', scoped_laws=list('Normal','StudentT'), endpoint_policy='outside_finite_real_profile'))
    add('interval', 'w1c_interval', c('a','b'), c('Real','Real'),
        list(result='SetOfReal', representation='closed_interval', order='lower_le_upper', scientific_admission='not_established'))
    out
}
sl_w1c_infer <- function(ast, env=list()) sl_c_infer(ast, env, sl_w1c_catalog())
