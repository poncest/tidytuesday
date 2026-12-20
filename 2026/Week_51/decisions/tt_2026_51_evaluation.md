# tt_2026_51 — evaluation (decision tables only)
Rules files (declared before each step, amendments dated): tt_2026_51_rules_step2.md, tt_2026_51_rules_region.md, tt_2026_51_rules_step5.md

| decision | alternatives | criterion | verdict | evidence pointer |
|---|---|---|---|---|
| Phase 0 stopping rule | repair the TT file / rebuild from DCMS cells | zeros in TT file not reported by DCMS | rebuild analysis from DCMS Tables 1a-1d; 2012-24 primary; 2025 sensitivity; 1998-2008 context | record s2 (129 + 121 padded zeros; 1,075 cells match; 2003 +7) |
| F0 instrument base rate | — | units outside own 95% band v proportional-growth null | 40 of 73 v null ~2: uneven growth is typical; Poisson exploratory only | checks_step2.py |
| A: where the rise went | — | F1 broad (mixed), F2 Norfolk lag | KEEP (F1 mixed in 12-14 v 21-23; F2 pass 10/10) | record s3 F1/F2 |
| B: Wales outgrew England | — | F4 | KEEP (Step 2 rule incl. simulation); after Amendment 1 rests on descriptive ratios only | record s3 Wales; rules_step2 Amendment 1 |
| D: Hampshire distinctive | — | F3(b) highest ratio every window | KILL (rank 2 in 2 windows); survives as largest contributor in A | checks_step2.py |
| E: ranks stable | — | F5 rho above fixed-means null | KILL (0.921 v null 0.931-0.947, 73 units) | checks_step2.py |
| R: East -> South | — | R3 not one county | KILL (SE+SW <= R without Hampshire in 3/5 windows); East note logged, no claim | checks_region.py |
| Sweep rejections | S4 lockdown, T4 bump, C3 null cloud, R2 map | data/story reasons | rejected (T4 reason corrected at Step 4) | session log |
| Finalists | S1, S2, W4, R3 | tiering | S1, S2, W4, R3; board -> render S1, S2, S12 | ask-the-board (simulated) |
| Cheap render | S1 / S2 / S12 | K1-K7 pass/fail (Amendment A) | all PASS; tie-break steps 1-2 tied, 3 n/a | cheap_render/ ; k7_cold_reads.md |
| Hero | S1 / S2 / S12 | editorial override (Steven), logged after cold reads | S1; rule result (three-way tie) kept; S2 optional exhibit; S12 dropped | rules_step5 "STEP 5 RESULT" |
| Benchmark line | comparison R 1.4217 / national R 1.4233 | one benchmark everywhere | national 1.4233; Norfolk-excluded 1.482 printed as sensitivity | record s3 F2 |
