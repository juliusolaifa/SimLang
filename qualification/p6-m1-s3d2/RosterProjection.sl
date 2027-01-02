method RegressionCoordinates {
    input n : ℕ₊
    input model : ℕ₊
    input x : ℝ(n)
    input y : ℝ(n)
    target FullIntercept : ℝ
    target FullSlope : ℝ
    target RestrictedIntercept : ℝ
    target RestrictedSlope : ℝ

    full = stats::regression(RFormula("y ~ x"), data = data(x, y), model = model)
    restricted = stats::regression(RFormula("y ~ 1"), data = data(x, y), model = model)
    output full_intercept : Estimate(FullIntercept) = coefficient_coordinate(full, "intercept")
    output full_intercept_se : StandardError(FullIntercept) = standard_error_coordinate(full, "intercept")
    output full_slope : Estimate(FullSlope) = coefficient_coordinate(full, "slope")
    output full_slope_se : StandardError(FullSlope) = standard_error_coordinate(full, "slope")
    output restricted_intercept : Estimate(RestrictedIntercept) = coefficient_coordinate(restricted, "intercept")
    output restricted_intercept_se : StandardError(RestrictedIntercept) = standard_error_coordinate(restricted, "intercept")
    output restricted_slope : Estimate(RestrictedSlope) = coefficient_coordinate(restricted, "slope")
}

study GovernedRegression {
    aims {
        "Verify registered full and intercept-only fits on the same authenticated ordered observations."
    }
    design {
        n : ℕ₊ = [20, 40]
        model : ℕ₊ = [1, 2]
        beta0 : ℝ = 0.5
        beta1 : ℝ = [0, 0.5]
        public(n, model)
    }
    generate {
        x = repeat_blocks(n, -1, 1)
        eta = beta0 + beta1 * x
        y ~ IndependentRows(model, eta, 1)
        observe(x, y)
    }
    targets {
        full_intercept : ℝ = beta0
        full_slope : ℝ = beta1
        restricted_intercept : ℝ = beta0
        restricted_slope : ℝ = beta1
    }
    method Native = RegressionCoordinates(n = context.n, model = context.model,
        x = observed.x, y = observed.y, FullIntercept = targets.full_intercept,
        FullSlope = targets.full_slope, RestrictedIntercept = targets.restricted_intercept,
        RestrictedSlope = targets.restricted_slope)
    evaluate {
        FullSlopeBias = bias(Native.full_slope, uncertainty = none)
        RestrictedSlopeBias = bias(Native.restricted_slope, uncertainty = none)
    }
    replication {
        seed = 20260303
        replicates = 4
    }
}
execute GovernedRegression {
    backend = serial
    store = "results/governed-regression"
}
report GovernedRegression {
    store = "results/governed-regression"
    snapshot = "governed-regression"
    table(FullSlopeBias, RestrictedSlopeBias)
}
