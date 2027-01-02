method AtomQueries {
    input X : ℝ(2)
    target T : ℝ
    P = PointMass(-1.25)
    B = Bernoulli(0.25)
    output point_mass : Estimate(T) = mass(P, -1.25)
    output point_outside : Estimate(T) = mass(P, -1)
    output point_cdf : Estimate(T) = cdf(P, -1.25)
    output point_quantile : Estimate(T) = quantile(P, 0.5)
    output point_mean : Estimate(T) = mean(P)
    output point_variance : Estimate(T) = variance(P)
    output bernoulli_mass : Estimate(T) = mass(B, 0)
    output bernoulli_outside : Estimate(T) = mass(B, 0.5)
    output bernoulli_cdf : Estimate(T) = cdf(B, 0.5)
    output bernoulli_tie : Estimate(T) = quantile(B, 0.75)
    output bernoulli_above : Estimate(T) = quantile(B, 0.875)
    output bernoulli_mean : Estimate(T) = mean(B)
    output bernoulli_variance : Estimate(T) = variance(B)
}
study AtomLawQueries {
    aims { "Compare represented atom queries with independent exact scalar arithmetic." }
    design { n : ℕ₊ = 2 }
    generate {
        X ~ PointMass(0) : n
        observe(X)
    }
    targets { zero : ℝ = 0 }
    method Query = AtomQueries(X = observed.X, T = targets.zero)
    evaluate {
        PointMassValue = bias(Query.point_mass, uncertainty = none)
        PointOutside = bias(Query.point_outside, uncertainty = none)
        PointCDF = bias(Query.point_cdf, uncertainty = none)
        PointQuantile = bias(Query.point_quantile, uncertainty = none)
        PointMean = bias(Query.point_mean, uncertainty = none)
        PointVariance = bias(Query.point_variance, uncertainty = none)
        BernoulliMass = bias(Query.bernoulli_mass, uncertainty = none)
        BernoulliOutside = bias(Query.bernoulli_outside, uncertainty = none)
        BernoulliCDF = bias(Query.bernoulli_cdf, uncertainty = none)
        BernoulliTie = bias(Query.bernoulli_tie, uncertainty = none)
        BernoulliAbove = bias(Query.bernoulli_above, uncertainty = none)
        BernoulliMean = bias(Query.bernoulli_mean, uncertainty = none)
        BernoulliVariance = bias(Query.bernoulli_variance, uncertainty = none)
    }
    replication {
        seed = 20261231
        replicates = 2
    }
}
execute AtomLawQueries {
    backend = serial
    store = "results/atom-queries"
}
report AtomLawQueries {
    store = "results/atom-queries"
    snapshot = "atom-queries"
    table(PointMassValue, PointOutside, PointCDF, PointQuantile, PointMean, PointVariance,
          BernoulliMass, BernoulliOutside, BernoulliCDF, BernoulliTie, BernoulliAbove,
          BernoulliMean, BernoulliVariance)
}
