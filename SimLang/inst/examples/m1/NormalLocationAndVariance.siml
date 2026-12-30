method NormalMeanEstimator {
    input n : ℕ₊
    input X : ℝ(n)
    target T : ℝ
    m = mean(X)
    s = sd(X)
    s2 = s^2
    se = sqrt(s2 / n)
    c = quantile(StudentT(n - 1), 0.975)
    h = c * se
    output estimate : Estimate(T) = m
    output standard_error : StandardError(T) = se
    output interval95 : ConfidenceSet(T) = interval(m - h, m + h)
}

method NormalVarianceEstimator {
    input n : ℕ₊
    input X : ℝ(n)
    target T : ℝ
    s = sd(X)
    s2 = s^2
    se = sqrt(2 * (s2^2) / (n - 1))
    output estimate : Estimate(T) = s2
    output standard_error : StandardError(T) = se
}

study NormalLocationAndVariance {
    aims {
        "Estimate Normal location and variance with procedure-specific standard errors."
        "Record represented Student interval coverage for the location target."
    }
    design {
        n : ℕ₊ = [4, 8]
        mu : ℝ = 0
        v : ℝ₊ = 4
        public(n)
    }
    generate {
        X ~ Normal(mu, v) : n
        observe(X)
    }
    targets {
        location : ℝ = mu
        variance : ℝ = v
    }
    method Location = NormalMeanEstimator(n = context.n, X = observed.X, T = targets.location)
    method Dispersion = NormalVarianceEstimator(n = context.n, X = observed.X, T = targets.variance)
    evaluate {
        LocationBias = bias(Location.estimate, uncertainty = none)
        VarianceBias = bias(Dispersion.estimate, uncertainty = none)
        LocationCoverage = coverage(Location.interval95, uncertainty = none)
    }
    replication {
        seed = 2026
        replicates = 4
    }
}

execute NormalLocationAndVariance {
    backend = serial
    store = "results/m1-normal-location-variance"
}

report NormalLocationAndVariance {
    store = "results/m1-normal-location-variance"
    snapshot = "m1-snapshot-001"
    table(LocationBias, VarianceBias, LocationCoverage)
}
