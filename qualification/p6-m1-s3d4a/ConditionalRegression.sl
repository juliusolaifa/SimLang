method FamilyProcedure {
    input n : ℕ₊
    input model : ℕ₊
    input x : ℝ(n)
    input y : ℝ(n)
    target Slope : ℝ

    full = stats::regression(RFormula("y ~ x"), data = data(x, y), model = model)
    restricted = if(model == 2, stats::regression(RFormula("y ~ 1"), data = data(x, y), model = model), not_applicable())
    df = residual_degrees_of_freedom(full)
    critical_student = if(model == 1, quantile(StudentT(df), 0.975), not_applicable())
    output full_slope : Estimate(Slope) = coefficient_coordinate(full, "slope")
    output restricted_slope : Estimate(Slope) = if(model == 2, coefficient_coordinate(restricted, "slope"), not_applicable())
}

study ConditionalRegression {
    aims {
        "Verify model selection and committed fitted outputs for two ordered row-law cases."
    }
    design {
        n : ℕ₊ = 20
        model : ℕ₊ = [1, 2]
        beta0 : ℝ = 0.5
        beta1 : ℝ = 0.5
        public(n, model)
    }
    generate {
        x = repeat_blocks(n, -1, 1)
        eta = beta0 + beta1 * x
        y ~ IndependentRows(model, eta, 1)
        observe(x, y)
    }
    targets {
        slope : ℝ = beta1
    }
    method Fit = FamilyProcedure(n = context.n, model = context.model, x = observed.x, y = observed.y, Slope = targets.slope)
    evaluate {
        FullBias = bias(Fit.full_slope, uncertainty = none)
    }
    replication {
        seed = 20260404
        replicates = 1
    }
}
execute ConditionalRegression {
    backend = serial
    store = "results/conditional-regression"
}
report ConditionalRegression {
    store = "results/conditional-regression"
    snapshot = "conditional-regression"
    table(FullBias)
}
