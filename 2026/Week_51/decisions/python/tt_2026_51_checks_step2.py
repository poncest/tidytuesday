import sys, numpy as np, pandas as pd
from scipy.stats import spearmanr, kendalltau, poisson
sys.path.insert(0, sys.argv[1]); from contemporary import load
pd.set_option("display.width", 250); pd.set_option("display.max_rows", 200)
rng = np.random.default_rng(20261220)
w = load(sys.argv[2])

# ---- populations ----
nat = w[w.available].groupby('Year').n.sum()
def pop(variant):
    a = w[w.available & (w.Area != 'Unknown')].copy()
    key = a.Area.replace({'Rutland': 'Leicestershire', 'Somerset': 'Gloucestershire'})
    a['Unit'] = key.replace({'Leicestershire': 'Leicestershire + Rutland',
                             'Gloucestershire': 'Gloucestershire + Somerset'})
    p = a.pivot_table(index=['Country', 'Unit'], columns='Year', values='n', aggfunc='sum')
    if variant == 'excluded':
        p = p.drop(index=[('England', 'Leicestershire + Rutland'), ('England', 'Gloucestershire + Somerset')])
    return p
W = {'primary 12-14 v 22-24': ([2012, 2013, 2014], [2022, 2023, 2024]),
     '12-13 v 23-24': ([2012, 2013], [2023, 2024]),
     '12-14 v 21-23': ([2012, 2013, 2014], [2021, 2022, 2023]),
     '13-15 v 22-24': ([2013, 2014, 2015], [2022, 2023, 2024]),
     '12-14 v 23-25 (prov.)': ([2012, 2013, 2014], [2023, 2024, 2025])}

print("== Populations ==")
b, l = W['primary 12-14 v 22-24']
print(f"NATIONAL (Table 1a, all rows): base {nat[b].mean():.1f}  late {nat[l].mean():.1f}  R {nat[l].mean()/nat[b].mean():.3f}")
unk = w[w.Area == 'Unknown'].pivot_table(index='Country', columns='Year', values='n')
print("Unknown rows (excluded from units):", {c: (round(unk.loc[c, b].mean(), 2), round(unk.loc[c, l].mean(), 2)) for c in unk.index})
print("Rutland 2022-24 mean (excluded by the Phase 0 dropna, now inside Leics+Rutland):",
      w[(w.Area == 'Rutland') & w.Year.isin(l)].n.mean())
for v in ['harmonized', 'excluded']:
    p = pop(v); print(f"COMPARISON {v}: units {len(p)}  base {p[b].mean(axis=1).sum():.1f}  late {p[l].mean(axis=1).sum():.1f}  R {p[l].mean(axis=1).sum()/p[b].mean(axis=1).sum():.3f}")

def table(p, b, l):
    base = p[b].mean(axis=1); late = p[l].mean(axis=1)
    R = late.sum() / base.sum()
    t = pd.DataFrame({'base': base, 'late': late, 'diff': late - base, 'ratio': late / base.replace(0, np.nan)})
    t['exp'] = base * R; t['excess'] = late - t.exp
    # Poisson on 3-yr (k-yr) sums
    k = len(l); lam = t.exp * k; obs = (late * k).round()
    t['z'] = (obs - lam) / np.sqrt(lam.replace(0, np.nan))
    t['hi95'] = poisson.ppf(0.975, (late * k).clip(lower=0)) / k   # upper bound on unit's own late mean
    return t, R

# ---- F0 instrument base rate ----
print("\n== F0 instrument base rate (null: every unit grows at R, Poisson on window sums) ==")
p = pop('harmonized'); t, R = table(p, b, l); k = len(l)
lam = (t.exp * k).values; basek = (t.base * len(b)).values
out = []
for _ in range(10000):
    sim = rng.poisson(lam); lo, hi = poisson.ppf(0.025, lam), poisson.ppf(0.975, lam)
    out.append(((sim < lo) | (sim > hi)).sum())
out = np.array(out)
obs_lo, obs_hi = poisson.ppf(0.025, lam), poisson.ppf(0.975, lam)
obs_out = ((t.late * k).round().values < obs_lo) | ((t.late * k).round().values > obs_hi)
print(f"units outside own 95% band: null mean {out.mean():.1f}, 97.5th pct {np.percentile(out,97.5):.0f}; OBSERVED {obs_out.sum()} of {len(t)}")
print("observed outside band:", sorted(t.index[obs_out].get_level_values(1)))
# null y/y Spearman under fixed means (cohort = all-years units)
coh = p.loc[:, 2012:2024].dropna(); coh = coh[coh.sum(axis=1) > 0]
mu = coh.mean(axis=1).values
null_rho = []
for _ in range(2000):
    s = rng.poisson(np.tile(mu, (13, 1)).T)
    null_rho.append(np.mean([spearmanr(s[:, j - 1], s[:, j])[0] for j in range(1, 13)]))
null_rho = np.array(null_rho)

# ---- F1 growth broad ----
print("\n== F1 growth broad ==")
f1 = []
for v in ['harmonized', 'excluded']:
    p = pop(v)
    for name, (bb, ll) in W.items():
        t, R = table(p, bb, ll); net = t['diff'].sum()
        s = t.sort_values('diff', ascending=False)
        top5 = s['diff'].head(5).sum() / net * 100
        el = t[t.base >= 5]; rose = (el['diff'] > 0).mean() * 100
        t2 = t.drop(index=s.index[0]); s2 = t2.sort_values('diff', ascending=False)
        top5x = s2['diff'].head(5).sum() / t2['diff'].sum() * 100; rosex = (t2[t2.base >= 5]['diff'] > 0).mean() * 100
        f1.append(dict(variant=v, window=name, R=round(R, 3), net=round(net, 1), largest=s.index[0][1],
                       largest_share=round(s['diff'].iloc[0] / net * 100, 1), top5_pct=round(top5, 1),
                       rose_base5_pct=round(rose, 1), n_base5=len(el), top5_wo_largest=round(top5x, 1), rose_wo_largest=round(rosex, 1)))
f1 = pd.DataFrame(f1); print(f1.to_string(index=False))

# ---- F2 Norfolk ----
print("\n== F2 Norfolk vs benchmark ==")
rows = []
for v in ['harmonized', 'excluded']:
    p = pop(v)
    for name, (bb, ll) in W.items():
        t, R = table(p, bb, ll); r = t.loc[('England', 'Norfolk')]
        rows.append(dict(variant=v, window=name, base=round(r.base, 1), late=round(r.late, 1), ratio=round(r.ratio, 3), R=round(R, 3),
                         expected=round(r.exp, 1), own_hi95=round(r.hi95, 1), below=bool(r.hi95 < r.exp), z=round(r.z, 1)))
print(pd.DataFrame(rows).to_string(index=False))
nsh = (pop('harmonized').loc[('England', 'Norfolk')] / nat * 100).round(1)
print("Norfolk series:", pop('harmonized').loc[('England', 'Norfolk')].astype(int).to_dict())
print("Norfolk share of national %:", nsh.to_dict())

# ---- F3 Hampshire ----
print("\n== F3 Hampshire ==")
rows = []
for v in ['harmonized', 'excluded']:
    p = pop(v)
    for name, (bb, ll) in W.items():
        t, R = table(p, bb, ll); big = t[t.base >= 20].sort_values('ratio', ascending=False)
        r = t.loc[('England', 'Hampshire')]
        rows.append(dict(variant=v, window=name, ratio=round(r.ratio, 2), R=round(R, 3), z=round(r.z, 1), share_of_net=round(r['diff'] / t['diff'].sum() * 100, 1),
                         rank_base20=int(list(big.index).index(('England', 'Hampshire')) + 1), n_base20=len(big),
                         runner_up=f"{big.index[1][1] if big.index[0][1]=='Hampshire' else big.index[0][1]} {big.ratio.iloc[1] if big.index[0][1]=='Hampshire' else big.ratio.iloc[0]:.2f}"))
print(pd.DataFrame(rows).to_string(index=False))
print("Hampshire series:", pop('harmonized').loc[('England', 'Hampshire')].astype(int).to_dict())
t, R = table(pop('harmonized'), b, l)
print("\nprimary window, units with base >= 20 by ratio:")
print(t[t.base >= 20].sort_values('ratio', ascending=False)[['base', 'late', 'ratio', 'excess', 'z']].round(2).to_string())

# ---- F4 Wales ----
print("\n== F4 Wales ==")
rows = []
for name, (bb, ll) in W.items():
    p = pop('harmonized'); t, R = table(p, bb, ll)
    E = t.loc['England']; Wl = t.loc['Wales']
    wb, wl = Wl.base.sum(), Wl.late.sum(); wr = wl / wb; er = E.late.sum() / E.base.sum()
    eb = E.base.values; el = E.late.values; acc = []
    tries = 0
    while len(acc) < 10000 and tries < 3_000_000:
        tries += 1
        sz = rng.integers(1, 12); idx = rng.choice(len(eb), sz, replace=False)
        gb = eb[idx].sum()
        if 0.8 * wb <= gb <= 1.2 * wb: acc.append(el[idx].sum() / gb)
    acc = np.array(acc)
    single = E[(E.base >= 0.5 * wb) & (E.base <= 1.5 * wb)]
    top = Wl['diff'].idxmax(); wo = Wl.drop(index=top)
    rows.append(dict(window=name, wales_base=round(wb, 1), wales_late=round(wl, 1), wales_ratio=round(wr, 2), england_ratio=round(er, 2),
                     groups=len(acc), share_groups_ge=round((acc >= wr).mean() * 100, 2), group_p975=round(np.percentile(acc, 97.5), 2),
                     singles=len(single), singles_ge=int((single.ratio >= wr).sum()), largest=top, ratio_wo_largest=round(wo.late.sum() / wo.base.sum(), 2)))
print(pd.DataFrame(rows).to_string(index=False))
print("Wales authorities with base 0 in primary window:", int((t.loc['Wales'].base == 0).sum()), "of", len(t.loc['Wales']))

# ---- F5 ranks ----
print("\n== F5 rank stability (fixed cohort, harmonized, Unknown excluded) ==")
print("cohort units:", len(coh), "| all-zero-year cells:", int((coh == 0).sum().sum()))
rho = {y: spearmanr(coh[y - 1], coh[y])[0] for y in range(2013, 2025)}
tau = {y: kendalltau(coh[y - 1], coh[y], variant='b')[0] for y in range(2013, 2025)}
print("y/y Spearman:", {y: round(v, 2) for y, v in rho.items()})
print("y/y Kendall tau-b:", {y: round(v, 2) for y, v in tau.items()})
print(f"mean y/y rho {np.mean(list(rho.values())):.3f}  | NULL fixed means: mean {null_rho.mean():.3f}, 2.5-97.5% [{np.percentile(null_rho,2.5):.3f}, {np.percentile(null_rho,97.5):.3f}]")
print(f"2012 v 2024 rho {spearmanr(coh[2012], coh[2024])[0]:.3f}, tau-b {kendalltau(coh[2012], coh[2024], variant='b')[0]:.3f}")
big = coh[coh.mean(axis=1) >= 10]
rb = np.mean([spearmanr(big[y - 1], big[y])[0] for y in range(2013, 2025)])
mub = big.mean(axis=1).values
nb = np.array([np.mean([spearmanr(s[:, j - 1], s[:, j])[0] for j in range(1, 13)]) for s in (rng.poisson(np.tile(mub, (13, 1)).T) for _ in range(2000))])
print(f"units with mean >= 10 (n={len(big)}): mean y/y rho {rb:.3f}; null [{np.percentile(nb,2.5):.3f}, {np.percentile(nb,97.5):.3f}]")

# ---- F6 distinctness ----
print("\n== F6 distinctness ==")
t, R = table(pop('harmonized'), b, l)
print(f"Hampshire share of net growth: {t.loc[('England','Hampshire'),'diff']/t['diff'].sum()*100:.1f}%")
tt = t[t.base >= 5]
print(f"corr(log base, log ratio), base >= 5: {np.corrcoef(np.log(tt.base), np.log(tt.ratio))[0,1]:.3f}  (n={len(tt)})")
q = pd.qcut(tt.base, 4); print("ratio by base quartile:\n", tt.groupby(q, observed=True).apply(lambda g: pd.Series({'units': len(g), 'pooled_ratio': g.late.sum() / g.base.sum(), 'median_ratio': g.ratio.median()})).round(2))
