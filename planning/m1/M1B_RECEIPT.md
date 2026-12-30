# M1B local native qualification

Candidate 0.0.0.9197, integrated source manifest a8112a3e69764379209faa3fc632a1581711e2453034d39795d25e33c890bf37 (172 files). R 4.5.2 installed the candidate. `Rscript --vanilla qualification/m1/verify.R . ../m1-library B` reported M1A and M1B PASS. Eight plan reservations were checked. Two selected draws (n=4 and n=8) matched independently generated R CMRG primitives exactly and Normal transforms within the approved tolerance. Explicit same-build replay passed; a cross-slot receipt and stale candidate were refused. Ambient RNG state was preserved.
