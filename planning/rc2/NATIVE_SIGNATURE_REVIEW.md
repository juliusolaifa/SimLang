# Separate native signature review

Owner direction is to review signatures separately before introducing native callables. The existing quantile(D, p), sd(x), finite sum and product, det(A) and inverse(A) conventions remain in scope. Density, probability mass, CDF, population moments, sample variance, linear-system solving and covariance factors can have qualified implementation contracts without new native callables.

A future signature decision needs to align measure and result type for density or mass, quantile endpoints and tail convention, moment existence and sample-versus-population typing, right-hand-side shape and rank for linear solving, and representation of covariance factors with reduced rank. This record does not adopt new syntax, names, or overloads.
