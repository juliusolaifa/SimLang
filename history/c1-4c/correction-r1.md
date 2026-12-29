# C1.4C-R1 canonical comparison fixture correction

Original commit 5283c117bcef9cb77d2dfed7248399c5eab2ad0c, version 0.0.0.9105, run 52529291798 attempt 1, job 162518300246 failed at assertion 8. Artifact 18146993341 SHA256 8287f3ed129f67a387fddaa07d9f6899777991e8f149ced00c2efc5f2a0529cb. All 2765 inherited assertions passed. Original runner archived unchanged. Log excerpt retains relevant lines (GitHub annotation prefix omitted).

The scalar constructor returns sign/digits/exponent; canonical registry maps sort fields into digits/exponent/sign. Compare canonical descriptors, verify field orders and each exact component, and reject a changed digits field. Four new assertions per scenario, 16 total. All existing assertions retained. No package source, mathematical contract, tolerance, acceptance criterion or version change. C1.6 gate remains unchanged. Native pending.
