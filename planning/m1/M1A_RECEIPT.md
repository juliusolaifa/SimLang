# M1A local native qualification

Baseline bf0602f5539ab35ed1cbd0ce18a90a35ad31f45b and the C7.7 freeze record were checked against all 256 Git package blobs and 168 integrated source entries. GitHub run 52838933869 job 163589541153 reported the C7.7 static freeze PASS. The adopted M0 bundle SHA-256 is 17d5ae803334cdca3de513b61f40124543fc5c5fc92b641b3383c3720dca1ec5; all nine listed payload hashes matched.

Candidate 0.0.0.9197 installed with R 4.5.2. Integrated source manifest 9c171a695fe10f7bebbc6eb7ac1ba7ee2464631d519e8238516d53d0cc50bc19 (171 files). Qualification command: `Rscript --vanilla qualification/m1/verify.R . ../m1-library A`. The native runner reported M1A PASS, covering shared static normalization, replay, exact producer/SE roles, nominal scope, refusal of a modified witness, unsupported uncertainty, and the unchanged default compiler refusal. No stochastic units were executed.
