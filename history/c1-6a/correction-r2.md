# C1.6A-R2 — assertion counter isolation

R1 commit 311e072d3af98f24c75b3db1919758eff9742340, package 0.0.0.9111, run 52576069027 attempt 1, native job 162680448253 FAIL. Evidence artifact 18166888478 SHA256 545a9a63a66454602d1880c1afd56baf9032d505455d0184594dc28a1f7bc9ac. Static verification 149 source hashes and 128 R files; all 3211 inherited assertions passed. Previous registry construction error was passed before the fixture counter failure. Actual error: Error in k + 1L : non-numeric argument to binary operator; Calls: check. R1 runner archived byte-for-byte; original C1.6A failure remains preserved.

The top-level registry-key iteration overwrote the integer assertion counter k with a list. Rename only the iteration variable to contract_key, retaining the exact key equality assertion and every other assertion. No package file, version, manifest, registry semantics, acceptance threshold or public compiler change. Native pending; C1.6B remains blocked until actual scoped PASS.
