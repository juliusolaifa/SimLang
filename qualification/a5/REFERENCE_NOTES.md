# Independent A5 mathematical references

For a fixed scenario write `lambda = exp(beta + B)`, `mu = exp(beta + tau^2/2)`, `X = mean(Y)` and `S = sum(Y)`. The Normal moment-generating function gives `m[k] = E(lambda^k) = exp(k*beta + k^2*tau^2/2)` for every positive integer k. Conditional on the single latent effect, each response has mean and variance lambda, the responses are independent, and S is Poisson with mean `n*lambda`.

By total expectation, variance and covariance,

```text
E(Y_i)              = mu
Var(lambda)         = mu^2 * (exp(tau^2) - 1)
Var(Y_i)            = mu + Var(lambda)
Cov(Y_i, Y_j)       = Var(lambda), for i != j within the same replication
Var(X)              = mu/n + Var(lambda)
```

The dependence term does not shrink with n. The study declares independent outer replications with a new private latent parent for each unit. The design and qualified randomization contracts establish that scope. Distinct stream addresses establish allocation identity.

## Total estimators and a partial estimator

The sample mean has bias zero and MSE `Var(X)`. The shrinkage estimator has bias `-0.2*mu` and MSE `0.64*Var(X) + 0.04*mu^2`. RMSE is the square root of the corresponding MSE. The paired mean-minus-shrinkage error difference is `0.2*X`, so its expected value is `0.2*mu`, its variance is `0.04*Var(X)`, and the covariance of the two errors is `0.8*Var(X)`.

The expression `exp(log(X))` is mathematically equal to X on `X > 0`. The native source retains the domain restriction. Its unavailable event is `S = 0`, with probability

```text
p0 = E[exp(-n*exp(beta + tau*Z))],  Z ~ standard Normal.
pi = 1 - p0.
```

The positive probability p0 makes unconditional bias, MSE and RMSE of the partial estimator undefined under the declared rule. For any integer j from 1 through 4, `E(X^j | S > 0) = E(X^j)/pi`, because the positive powers vanish at zero. The successful log-exp estimator therefore has bias `mu/pi - mu` and MSE `(Var(X) - mu^2*p0)/pi`. Its paired error difference from the ordinary sample mean is exactly zero on the shared success event. Conditioning the ordinary estimator on that event changes its population and its bias.

The independent R reference integrates over Z in [-12,12]. The omitted integral is bounded by `2*pnorm(-12)` because the integrand before multiplying by the Gaussian density lies in [0,1]. The program compares a single adaptive quadrature with an interval partition and reports the integrator's numerical error estimates separately from the rigorous tail bound. It performs no stochastic sampling or optimization. A run with four successes has probability `pi^4`, which does not establish that p0 vanishes.

## Joint moments and Monte Carlo uncertainty

The Poisson falling factorial moments give `E(X^j) = sum(S(j,k) * n^(k-j) * m[k])` for j up to 4, where `S(j,k)` are Stirling numbers of the second kind. The reference multiplies the error and squared-error polynomials and applies these moments to obtain joint covariance. Conditional joint covariance uses the success moments. Covariance with the failure indicator of an ordinary polynomial h is `p0 * (h(0) - E(h(X)))`.

For an independent outer cohort of size R, the exact variance of the empirical mean of a contribution h is `Var(h)/R`. A bias or MSE plug-in MCSE uses the sample standard deviation of the relevant complete-cohort contributions divided by `sqrt(R)`. For positive MSE, RMSE uses the derivative `1/(2*sqrt(MSE))`. The supplied moment table includes both joint and paired first-order covariance quantities. For the conditional mean of h the ratio influence contribution is `I(success)*(h - E(h|success))/pi`, with a piecewise zero on the failure event rather than evaluation of an unavailable operand. Conditional ratios require a positive population probability and a positive realized success count. The usual conditional sample variance requires at least two successes. These results establish mathematical applicability under the ideal fixed independent outer model. They do not grant a native uncertainty contract to the Poisson-lognormal route. An observed zero spread or failure count in four replications does not establish zero population uncertainty.

## Prospective represented work

The registered scalar Normal profile uses two primitive operands and the positive-rate scalar Poisson profile uses one. The proposed ceiling is `32*2 + 240*1 = 304` primitive transitions, with 64 stream assignments and 272 planned generated elements. The operational `max_observations` counter counts both private latent draws and observable responses. Only 240 responses are released.

With minimum represented uniform `1/4294967088`, the magnitude of a standard Normal Box–Muller innovation is bounded by approximately 6.661. Under the registered factors, the represented rates bounded this way lie approximately between 0.000173 and 287.3, within the RC2 positive-rate numerical scope [2^-30, 1024]. The ideal Normal effect itself has unbounded support. The finite primitive grid and Poisson quantile boundary guards remain represented-backend qualifications. This resource derivation supplies no dispatch authority and does not assert ideal-law exactness.
