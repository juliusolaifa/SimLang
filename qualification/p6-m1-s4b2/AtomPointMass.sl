method SampleMean {
    input X : ℝ(4)
    target T : ℝ
    output estimate : Estimate(T) = mean(X)
}
study AtomPointMass {
    aims { "Verify deterministic atom custody for a repeated real sample." }
    design {
        n : ℕ₊ = 4
        atom : ℝ = -1.25
        public(n)
    }
    generate {
        X ~ PointMass(atom) : n
        observe(X)
    }
    targets { location : ℝ = atom }
    method Average = SampleMean(X = observed.X, T = targets.location)
    evaluate { Bias = bias(Average.estimate, uncertainty = none) }
    replication {
        seed = 20261231
        replicates = 2
    }
}
execute AtomPointMass {
    backend = serial
    store = "results/atoms"
}
report AtomPointMass {
    store = "results/atoms"
    snapshot = "atoms"
    table(Bias)
}
