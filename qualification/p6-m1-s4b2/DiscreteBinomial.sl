method SampleMean {
    input X : ℕ(4)
    target T : ℝ
    output estimate : Estimate(T) = mean(X)
}
method LawQueries {
    input X : ℕ(4)
    target T : ℝ
    D = Binomial(7, 0.375)
    output mass_at : Estimate(T) = mass(D, 2)
    output mass_outside : Estimate(T) = mass(D, 2.5)
    output cdf_at : Estimate(T) = cdf(D, 2.5)
    output quantile_lo : Estimate(T) = quantile(D, 0.05)
    output quantile_hi : Estimate(T) = quantile(D, 0.99)
    output law_mean : Estimate(T) = mean(D)
    output law_variance : Estimate(T) = variance(D)
    output endpoint : Estimate(T) = mass(Binomial(0, 0.375), 0)
}
study DiscreteBinomial {
    aims { "Verify bounded Binomial sampling and deterministic native law queries." }
    design {
        n : ℕ₊ = 4
        p : ℝ = [0.375, 0, 1]
        public(n)
    }
    generate {
        X ~ Binomial(7, p) : n
        observe(X)
    }
    targets {
        location : ℝ = 7 * p
        zero : ℝ = 0
    }
    method Average = SampleMean(X = observed.X, T = targets.location)
    method Query = LawQueries(X = observed.X, T = targets.zero)
    evaluate {
        Bias = bias(Average.estimate, uncertainty = none)
        q_mass_at = bias(Query.mass_at, uncertainty = none)
        q_mass_outside = bias(Query.mass_outside, uncertainty = none)
        q_cdf_at = bias(Query.cdf_at, uncertainty = none)
        q_quantile_lo = bias(Query.quantile_lo, uncertainty = none)
        q_quantile_hi = bias(Query.quantile_hi, uncertainty = none)
        q_law_mean = bias(Query.law_mean, uncertainty = none)
        q_law_variance = bias(Query.law_variance, uncertainty = none)
        q_endpoint = bias(Query.endpoint, uncertainty = none)
    }
    replication {
        seed = 20261231
        replicates = 2
    }
}
execute DiscreteBinomial {
    backend = serial
    store = "results/discrete"
}
report DiscreteBinomial {
    store = "results/discrete"
    snapshot = "discrete"
    table(Bias, q_mass_at, q_mass_outside, q_cdf_at, q_quantile_lo, q_quantile_hi, q_law_mean, q_law_variance, q_endpoint)
}
