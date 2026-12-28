# TT 2026 W52 - Evidence Scorecard rules
Written 2026-12-28, BEFORE the tests below were run.
Already seen when written: 2018 hybrid IQR 2,950-3,000; 68% of the 4-year hybrid cohort unchanged, 52% without
Springer Nature; share at 3,000 by publisher; hybrid growth 2.07x = 1.88x articles x 1.10x fee.
Not yet seen: fill artifact, random-pair test, field test, article weighting, within/between split, leave-one-out for A, C, D.

Candidates (hybrid, 2018 unless said):
 A  Hybrid list prices are nearly uniform across journals
 B  Most hybrid list prices did not move, 2015-18
 C  Hybrid fee growth came from more articles, not higher prices
 D  Same price whatever the field

Criteria, pass/fail, no weights:
 E1 Instrument: holds on rows with an "actual" price source only (no older/newer/current fills); headline share moves <= 5 points
 E2 One member: holds with each publisher left out in turn
    A: P(two random journals share a price) stays >= 0.20 and above gold's; B: unchanged share > 50%;
    C: article factor > fee factor; D: every field's median within 3,000 +/- 10%
 E3 Not already stated or drawn by the source
 E4 A reader would feel the size of it
 E5 Holds as a system-level claim, without a publisher comparison
A candidate with any FAIL is not the headline. It may become a companion layer or a constraint.
Independent units: always report how many publishers' decisions the journals collapse into.

## Added AFTER the Step 2 results (logged by timing)
Reason: D passes on pooled medians, which sit on the 2,950-3,000 heap and can hide a mix effect. D must also survive:
 D1 actual-source rows only: medians within 3,000 +/- 10%
 D2 within journals whose publisher does NOT use one flat price (modal share < 90%): field medians within 3,000 +/- 10%
 D3 comparison: the same field medians among fee-charging gold journals (context, no pass mark)
If D2 fails, D's claim is reworded or dropped, not disclosed away.

## Candidate E, formed AFTER D2 failed (post hoc, logged by timing); rule written before its test
 E  Two pricing systems: about half of hybrid journals sit under one flat price in every field; in the other half, field matters
 Group rule: publisher's modal hybrid price covers >= 90% of its 2018 hybrid journals = flat; otherwise journal-priced
 Circularity: the grouping is defined on price, so "flat journals cost the same" is built in and is never the finding.
 The findings are the SIZE of the flat group and the field gap in the other group.
 Pass: (a) grouping is identical in all four years, or the exception is reported; (b) the humanities + social science median is
 at least $250 below the natural + medical median in the journal-priced group, and still is with either member left out
