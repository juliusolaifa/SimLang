method CenterEstimate {
    input center : ℝ
    target location : ℝ
    output estimate : Estimate(location) = center
}
method SharedContrast {
    input center : ℝ
    input spread : ℝ₀₊
    input unavailable : ℝ
    target location : ℝ
    output estimate : Estimate(location) = center + spread
    output affected : Estimate(location) = unavailable
}
study SharedStatistics {
    aims {
        "Verify that two methods use one shared observed sample and one committed center port."
        "Verify that a failed shared port withholds its dependent metric."
    }
    design {
        n : ℕ₊ = 4
        mu : ℝ = 1
        variance : ℝ₊ = 4
        public(n)
    }
    generate {
        X ~ Normal(mu, variance) : n
        observe(X)
    }
    targets {
        location : ℝ = mu
    }
    operation Statistics {
        output center : ℝ = mean(X)
        output spread : ℝ₀₊ = sd(X)
        output failed : ℝ = 1 / (center - center)
    }
    method Center = CenterEstimate(center = Statistics.center, location = targets.location)
    method Contrast = SharedContrast(center = Statistics.center, spread = Statistics.spread, unavailable = Statistics.failed, location = targets.location)
    evaluate {
        CenterBias = bias(Center.estimate, uncertainty = none)
        ContrastBias = bias(Contrast.estimate, uncertainty = none)
        AffectedBias = bias(Contrast.affected, uncertainty = none)
    }
    replication {
        seed = 20261230
        replicates = 2
    }
}
execute SharedStatistics {
    backend = serial
    store = "results/shared-statistics"
}
report SharedStatistics {
    store = "results/shared-statistics"
    snapshot = "shared-statistics"
    table(CenterBias, ContrastBias, AffectedBias)
}
