method SampleMean {
    input n : ℕ₊
    input X : ℝ(n)
    target T : ℝ

    m = mean(X)

    output estimate : Estimate(T) = m
}

study SampleMeanDemo {
    aims {
        "Estimate a Normal mean and report empirical bias and RMSE."
    }

    design {
        n : ℕ₊ = 4
        mu : ℝ = 0
        v : ℝ₊ = 1
        public(n)
    }

    generate {
        X ~ Normal(mu, v) : n
        observe(X)
    }

    targets {
        location : ℝ = mu
    }

    method Average = SampleMean(
        n = context.n,
        X = observed.X,
        T = targets.location
    )

    evaluate {
        Bias = bias(Average.estimate, uncertainty = none)
        RMSE = rmse(Average.estimate, uncertainty = none)
    }

    replication {
        seed = 2026
        replicates = 4
    }
}

execute SampleMeanDemo {
    backend = serial
    store = "results/sample-mean-demo"
}

report SampleMeanDemo {
    store = "results/sample-mean-demo"
    snapshot = "sample-mean-demo"
    table(Bias, RMSE)
}
