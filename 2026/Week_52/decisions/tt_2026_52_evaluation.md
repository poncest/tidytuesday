# TT 2026 W52 - Evaluation (tables only)
Status 2026-12-28: scorecard A-E killed or context; currency lead passed 5 of 5; sweep done. Figures from sandbox Python, to be reproduced in R on the Mac.

| Candidate | E1 instrument | E2 one member out | E3 new vs source | E4 felt | E5 system-level | Verdict |
|---|---|---|---|---|---|---|
| A prices nearly uniform (44.2% at $3,000; random pair equal 22.7%) | PASS (44.3% actual-only) | FAIL: pair 19.9% without Sage, 12.4% without Springer Nature (floor 20%) | PASS | PASS | FAIL | Killed |
| B most prices unchanged 2015-18 (68.3%) | PASS (67.2% actual-only) | FAIL on actual-only rows: 47.7% without Springer Nature (52.3% on all rows) | PASS | PASS | FAIL | Killed |
| C growth from articles, not price (1.88x v 1.10x) | PASS (1.99x v 1.11x) | PASS in all five | PASS, thin: derivable from the paper's tables | FAIL: the expected answer | PASS | Context |
| D same price whatever the field | PASS | PASS on pooled medians; FAIL on added check D2: $2,500 v $3,000 in journal-priced group | PASS | PASS | FAIL | Killed |
| E two pricing systems (post hoc) | not run | FAIL: field gap $500 -> $100 without Elsevier (floor $250) | PASS | PASS | FAIL | Killed |

| Decision by timing | Detail |
|---|---|
| D1-D3 added after Step 2 results | pooled medians can hide a mix effect |
| E formed after D2 failed | rule written before its test; grouping is defined on price, so uniformity inside it is not a finding |
| Independent units | 4,802 hybrid journals (2018) = 5 publishers' policies |

| Currency lead (rules: tt_2026_52_rules_currency.md) | Verdict | Evidence |
|---|---|---|
| 1 2016 USD list price | PASS | Archived publisher pages, screenshots read: Scientific Reports Feb 2 and Jun 19, 2016, GBP 990 / $1,495; BMC Feb 27, 2016, GBP 1370 / $2145. 22 readable BMC journals matched to the data: lower column = page GBP x 1.3241 in 22, upper column = page USD in 21 |
| 2 Conversion | PASS | 2016 dataset article: original currency kept, converted at 30 June 2016; Fed rate that day 1.3242 v 1.3241 in the data; 2017 and 2018 fees repeat it at about 1.2993 and 1.3204 |
| 3 Materiality | PASS | Outside-confirmed prices only: 53% of the fall disappears (floor 50%); dataset dollar column: 72%. Fixed journals, 2016 v 2015: 87.6 v 101.1; holds with each publisher and both megajournals left out (weakest: 92.3 v 99.9) |
| 4 System-level | PASS, with disclosure | True without naming a publisher; but 200 of 205 converted fees are one publisher's, and without it 37% disappears |
| 5 Originality | PASS, limited search | Paper gives both estimates and mentions currency differences; no explanation of the fall found there or in the 2024 follow-up |
| Kill K1 / K2 / K3 | not triggered | dollar prices recorded in 2016 were flat or up |

| Mechanism | Detail |
|---|---|
| Lower-of-two rule | From 2016 two sources disagree; the paper's lower estimate takes the smaller, usually the converted pound price. Disclosed method choice, not an error |

| Cheap render, Claude's pre-check (not reader testing) | G2 dot field + tag | G1 tag + fork | G3 two rays |
|---|---|---|---|
| C1 difference visible first | PASS | PASS: size and direction; the 215 v 11 is text only | FAIL: two close lines; difference sits in numerals beside the chart |
| C2 why the records differ | PASS, tag sits apart from its panel | PASS | PASS only through two line notes |
| C3 finding stated, payments not implied | PASS, rests on the caption | PASS, rests on the caption | PASS, rests on the caption |
| C4 whole set shown | PASS, 338 | PASS, but 330 in the lines v 338 in the title | PASS, 338, many dots overlap |
| C5 one meaning per color, no second sentence | PASS | FAIL: index with no axis, needs its base note | FAIL: burgundy marks conversions in dots, cuts in numerals; stray column at $2,950 unexplained |
| C6 no wrongdoing or change implied | PASS | PASS | PASS |
| Pre-check | passes 6 of 6 | 5 of 6 | 4 of 6 |

| Decision by timing | Detail |
|---|---|
| G1 label fix after first look | upper label touched the gray line; layout defect, fixed before verdict |
| Headline H1 v H2, rendered on G2 | H1 names both numbers drawn; H2's 204 is not drawn anywhere |
| 193 of the 215 apparent cuts are converted pound prices | found while building the renders, after the rules; may inform a label, not the headline |
| First look, C1-C3 | G2 passes all three; G1 and G3 kept as supporting material. Informed look, not a cold read |
| Final wording | "one price per journal for 2015, two for most in 2016": checked in the 338 (0 v 216). "A second source appeared in 2016" not used: 17 of the 2015 prices already came from it |
| Lower-of-two rule | Can only add cuts, never remove them; the finding is the size and its source, not the direction |
| 193-of-215 label | Kept in the final build, one line beside the count |

| Step 7.5 and chart-eval, first saved PNG (3200 x 2880, sha256 f78d06eb) | Verdict | Change |
|---|---|---|
| Kanso | WARN: more copy than the finding needs | subtitle, panel, and example wording shortened |
| Yugen, Shibumi, Fukinsei, Seijaku, Shizen, Datsuzoku, Ma | PASS | none |
| Jo-ha-kyu | WARN, accepted: the title gives both counts, the price example carries the turn | none |
| Small text at 390 px wide | FAIL: 11 pt on a 10 in canvas is 6 px | canvas 7.5 x 8.75 in, body 12.5 pt (9 px), subtitle 14 pt (10 px) |
| Gray dot outline | 2.9:1, under 3:1 | #8C847C, 3.3:1 |
| chart-eval | FIX FIRST | re-run both on the next saved PNG |
| Second saved PNG (2400 x 2800) | layout and phone text PASS; big numeral at x = 81 px, limit 86 | numerals moved to the text margin; 193 label reworded; script renamed 2026_52.R; final gates on the next saved PNG |
| Final saved PNG (2400 x 2800, sha256 55e078db) | Step 7.5: eight PASS, Jo-ha-kyu WARN accepted. chart-eval SHIP. Ink extent 89 to 2287 | none |
