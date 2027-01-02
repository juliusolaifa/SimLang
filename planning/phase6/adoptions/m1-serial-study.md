# Adopted M1 serial study scheduling and task reconciliation

The owner selected **evaluation, immutable snapshots and scientific reports** as
the next development group. This adopts qualified PR #15 as its prerequisite
within the existing M1 route.

| Item | Exact evidence |
| --- | --- |
| Qualified PR | [#15](https://github.com/juliusolaifa/SimLang/pull/15) |
| Candidate commit | `d6f6316d6174aedd96d19cb2065a724738b093bc` |
| Qualified and integrated tree | `433aef644b07f60cfaee12d3dd903a3e3734d88e` |
| Main integration commit | `6f6bd8bbaf141624875a7d4de0aa9062e2b6b13e` |
| Previous main | `127f5d9a3b773f02cee935cc1efcd735e3736e0b` |
| Linux run | [53226121361](https://github.com/juliusolaifa/SimLang/actions/runs/53226121361), attempt 1 |
| Job | `164828040214` |
| Original artifact | [18436826469](https://github.com/juliusolaifa/SimLang/actions/runs/53226121361/artifacts/18436826469) |
| Artifact SHA-256 | `4bff05d1802016bd23a3df43205f046e9c14669ea935e0c1114c665704e92aa5` |

The exact Linux candidate passed 34 coordinator gates and 231 native tests,
including all 214 retained test names and 17 serial controls. Independent review
verified the original ZIP, 5,528 manifest payloads, the 133-file source manifest,
and the exact 29-file binary bundle. Both final authority and custody reviews
passed without blocking findings. The integration preserves the qualified tree.

The adopted component schedules the complete original fixed producer roster
under one live occurrence, preserves original records and assignments across
units, and reconciles every registered task. Its primary corpus contains two
studies, 12 units, 272 tasks, 184 committed generator/consumer tasks and 32
explicitly deferred evaluation tasks. Producer completion does not itself close
scientific units or admit a report.

Original development failures, corrections and independent reviews remain in
the retained dev.8 review archive, SHA-256
`b52e0bb1c43d46ab12dd77d9a17299525afbb19ae1ad1a9cda5f0b7118b516e1`.
The published Linux candidate passed on its first attempt.

This adoption authorizes the next evaluation/report group within the adopted
bounded M1 contract. Same-binding recovery, integrated public `run`, complete
M1 closure, original scientific campaigns and later milestones retain their
separate gates. The frozen R reference is `0.0.0.9214` at
`ee38b7f630baa7f152c7fde92af88762432a3879`; adopted Book IV is
`4bf25f870b01f627a5acda1436beddf816824083`.
