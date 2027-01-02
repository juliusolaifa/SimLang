method ObservedMeans {
    input n : ℕ₊
    input x : ℝ(n)
    input y : ℝ(n)
    target ResponseMean : ℝ
    target PredictorMean : ℝ
    response_mean = mean(y)
    predictor_mean = mean(x)
    output response : Estimate(ResponseMean) = response_mean
    output predictor : Estimate(PredictorMean) = predictor_mean
}

study OrderedRegressionResponses {
    aims {
        "Verify ordered generator inputs and authenticated fixed predictor and response projections."
    }
    design {
        n : ℕ₊ = [20, 40]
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
        response_mean : ℝ = 0
        predictor_mean : ℝ = 0
    }
    method Observed = ObservedMeans(n = context.n, x = observed.x, y = observed.y,
        ResponseMean = targets.response_mean, PredictorMean = targets.predictor_mean)
    evaluate {
        ObservedResponseMean = bias(Observed.response, uncertainty = none)
        ObservedPredictorMean = bias(Observed.predictor, uncertainty = none)
    }
    replication {
        seed = 20260303
        replicates = 1
    }
}
execute OrderedRegressionResponses {
    backend = serial
    store = "results/ordered-regression-responses"
}
report OrderedRegressionResponses {
    store = "results/ordered-regression-responses"
    snapshot = "ordered-regression-responses"
    table(ObservedResponseMean, ObservedPredictorMean)
}
