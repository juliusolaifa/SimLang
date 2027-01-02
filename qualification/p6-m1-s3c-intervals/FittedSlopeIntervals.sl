method RegisteredSlopeIntervals {
    input n : ℕ₊
    input model : ℕ₊
    input x : ℝ(n)
    input y : ℝ(n)
    target Slope : ℝ

    fitted = stats::regression(RFormula("y ~ x"), data = data(x, y), model = model)
    output wald : ConfidenceSet(Slope) = interval(
        coefficient_coordinate(fitted, "slope") - quantile(Normal(0, 1), 0.975) * standard_error_coordinate(fitted, "slope"),
        coefficient_coordinate(fitted, "slope") + quantile(Normal(0, 1), 0.975) * standard_error_coordinate(fitted, "slope"))
    # STUDENT_START
    output student : ConfidenceSet(Slope) = interval(
        coefficient_coordinate(fitted, "slope") - quantile(StudentT(residual_degrees_of_freedom(fitted)), 0.975) * standard_error_coordinate(fitted, "slope"),
        coefficient_coordinate(fitted, "slope") + quantile(StudentT(residual_degrees_of_freedom(fitted)), 0.975) * standard_error_coordinate(fitted, "slope"))
    # STUDENT_END
}

study FittedSlopeIntervals {
    aims {
        "Check the admitted slope intervals against independent fixed-design regression arithmetic."
    }
    design {
        n : ℕ₊ = [20, 40]
        model : ℕ₊ = 1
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
        theta : ℝ = beta1
    }
    method Native = RegisteredSlopeIntervals(n = context.n, model = context.model,
        x = observed.x, y = observed.y, Slope = targets.theta)
    evaluate {
        WaldCoverage = coverage(Native.wald, uncertainty = none)
        StudentCoverage = coverage(Native.student, uncertainty = none)
    }
    replication {
        seed = 20260404
        replicates = 1
    }
}
execute FittedSlopeIntervals {
    backend = serial
    store = "results/fitted-slope-intervals"
}
report FittedSlopeIntervals {
    store = "results/fitted-slope-intervals"
    snapshot = "fitted-slope-intervals"
    table(WaldCoverage, StudentCoverage)
}
