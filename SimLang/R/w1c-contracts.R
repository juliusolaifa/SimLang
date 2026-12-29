# W1C1: compatibility projection of the common exact signature catalog.
# Retains the historical opt-in static typing boundary, not numerical dispatch.
sl_w1c_catalog <- function() sl_c2_catalog("W1C")
sl_w1c_infer <- function(ast, env=list()) sl_c_infer(ast, env, sl_w1c_catalog())
