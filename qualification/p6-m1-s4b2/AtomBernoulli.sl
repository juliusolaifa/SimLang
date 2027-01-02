method SampleMean {
    input X : ℕ(4)
    target T : ℝ
    output estimate : Estimate(T) = mean(X)
}
study AtomBernoulli {
    aims { "Verify the exact Bernoulli endpoint and represented interior grid regimes." }
    design {
        n : ℕ₊ = 4
        p : ℝ = [0, 0.5, 1]
        public(n)
    }
    generate {
        X ~ Bernoulli(p) : n
        observe(X)
    }
    targets { location : ℝ = p }
    method Average = SampleMean(X = observed.X, T = targets.location)
    evaluate { Bias = bias(Average.estimate, uncertainty = none) }
    replication {
        seed = 20261231
        replicates = 2
    }
}
execute AtomBernoulli {
    backend = serial
    store = "results/atoms"
}
report AtomBernoulli {
    store = "results/atoms"
    snapshot = "atoms"
    table(Bias)
}
