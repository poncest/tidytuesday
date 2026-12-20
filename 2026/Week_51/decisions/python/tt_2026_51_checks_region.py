import sys, numpy as np, pandas as pd
from scipy.stats import poisson
sys.path.insert(0, sys.argv[1]); from contemporary import load
pd.set_option("display.width", 250)
rng = np.random.default_rng(20261220)
w = load(sys.argv[2]); ods = sys.argv[2]

# ---- generator: county -> ONS region (every assignment written out) ----
REG = {
 'East of England': ['Bedfordshire', 'Cambridgeshire and Peterborough', 'Essex', 'Hertfordshire', 'Norfolk', 'Suffolk'],
 'East Midlands': ['Derbyshire', 'Leicestershire', 'Lincolnshire', 'Northamptonshire', 'Nottinghamshire', 'Rutland'],
 'London': ['London, Greater'],
 'North East': ['Durham and Darlington', 'Northumberland', 'Teesside, Redcar & Cleveland', 'Tyne and Wear'],
 'North West': ['Cheshire and Merseyside', 'Cumbria', 'Lancashire', 'Manchester, Greater'],
 'South East': ['Berkshire', 'Buckinghamshire and Milton Keynes', 'Hampshire', 'Isle of Wight', 'Kent', 'Oxfordshire', 'Surrey', 'Sussex, East', 'Sussex, West'],
 'South West': ['Cornwall', 'Devon', 'Dorset', 'Gloucestershire', 'Somerset', 'Wiltshire and Swindon'],
 'West Midlands': ['Herefordshire', 'Shropshire', 'Staffordshire', 'Warwickshire', 'West Midlands', 'Worcestershire'],
 'Yorkshire and The Humber': ['Lincolnshire, North and North East', 'Yorkshire, East', 'Yorkshire, North', 'Yorkshire, South', 'Yorkshire, West'],
 'Unknown': ['Unknown']}
c2r = {c: r for r, cs in REG.items() for c in cs}
e = w[(w.Country == 'England') & w.available].copy()
missing = sorted(set(e.Area) - set(c2r)); dup = len(c2r) != sum(len(v) for v in REG.values())
assert not missing and not dup, (missing, dup)
e['Region'] = e.Area.map(c2r)

t2 = pd.read_excel(ods, sheet_name='Table_2', engine='odf', header=6, dtype=str)
t2['Region'] = t2.iloc[:, 0].str.replace('\xa0', ' ').str.strip()
t2 = t2.rename(columns={'2025 (prov.)': '2025'}).set_index('Region')
t2 = t2[[str(y) for y in range(2012, 2026)]].apply(pd.to_numeric); t2.columns = t2.columns.astype(int)

# ---- G0 ----
cs = e.groupby(['Region', 'Year']).n.sum().unstack()
diff = (cs - t2.loc[cs.index]).abs()
print("== G0 county sums v Table 2 ==  max abs diff:", int(diff.max().max()), "| cells:", diff.size)
if diff.max().max() > 0: print(diff[diff.sum(axis=1) > 0])
print("Table 2 England total = Table 1a England:", bool((t2.loc['England total'] == e.groupby('Year').n.sum()).all()))

nat = w[w.available].groupby('Year').n.sum()
regions = [r for r in REG if r != 'Unknown']
W = {'primary 12-14 v 22-24': ([2012, 2013, 2014], [2022, 2023, 2024]),
     '12-13 v 23-24': ([2012, 2013], [2023, 2024]),
     '12-14 v 21-23': ([2012, 2013, 2014], [2021, 2022, 2023]),
     '13-15 v 22-24': ([2013, 2014, 2015], [2022, 2023, 2024]),
     '12-14 v 23-25 (prov.)': ([2012, 2013, 2014], [2023, 2024, 2025])}
T = pd.concat([t2.loc[regions], t2.loc[['Wales total', 'Northern Ireland total']].rename(index=lambda s: s.replace(' total', ''))])

print("\n== Region counts, every year (Table 2) ==")
print(T.astype(int).to_string())
print("\n== Region share of national total %, every year ==")
print((T / nat * 100).round(1).to_string())

def win(df, b, l):
    base = df[b].mean(axis=1); late = df[l].mean(axis=1)
    R = nat[l].mean() / nat[b].mean()
    out = pd.DataFrame({'base': base, 'late': late, 'ratio': late / base, 'share_b': base / nat[b].mean() * 100, 'share_l': late / nat[l].mean() * 100})
    out['share_chg'] = out.share_l - out.share_b; out['excess'] = late - base * R
    k = len(l); out['z_expl'] = (late * k - base * R * k) / np.sqrt(base * R * k)
    return out, R

print("\n== Region windows (R = national ratio) ==")
res = {}
for name, (b, l) in W.items():
    o, R = win(T, b, l); res[name] = (o, R)
    print(f"\n-- {name}  R={R:.3f}"); print(o.round(2).to_string())

# ---- R1, R2 ----
print("\n== R1 direction / R2 magnitude ==")
rows = []
for name, (o, R) in res.items():
    eoe = o.loc['East of England']; s = o.loc[['South East', 'South West']]
    sr = s.late.sum() / s.base.sum(); schg = s.share_chg.sum()
    rows.append(dict(window=name, R=round(R, 3), EoE_ratio=round(eoe.ratio, 3), SESW_ratio=round(sr, 3),
                     R1=bool(eoe.ratio < R and sr > R), EoE_share_chg=round(eoe.share_chg, 2), SESW_share_chg=round(schg, 2)))
r12 = pd.DataFrame(rows); print(r12.to_string(index=False))
p = r12.iloc[0]
print("R2 primary:", bool(p.EoE_share_chg <= -3 and p.SESW_share_chg >= 3), "| signs every window:",
      bool((r12.EoE_share_chg < 0).all() and (r12.SESW_share_chg > 0).all()))

# ---- R3 leave-largest-out ----
print("\n== R3 not one county ==")
pc = e.pivot_table(index=['Region', 'Area'], columns='Year', values='n', aggfunc='sum')
rows = []
for name, (b, l) in W.items():
    R = nat[l].mean() / nat[b].mean()
    eo = pc.loc['East of England'].drop(index='Norfolk'); ss = pd.concat([pc.loc['South East'], pc.loc['South West']]).drop(index='Hampshire')
    er = eo[l].mean(axis=1).sum() / eo[b].mean(axis=1).sum(); sr = ss[l].mean(axis=1).sum() / ss[b].mean(axis=1).sum()
    # also drop the next largest
    eo2 = eo.drop(index='Essex'); ss2 = ss.drop(index='Wiltshire and Swindon')
    rows.append(dict(window=name, R=round(R, 3), EoE_wo_Norfolk=round(er, 3), pass_E=bool(er < R),
                     SESW_wo_Hampshire=round(sr, 3), pass_S=bool(sr > R),
                     EoE_wo_Norfolk_Essex=round(eo2[l].mean(axis=1).sum() / eo2[b].mean(axis=1).sum(), 3),
                     SESW_wo_Hants_Wilts=round(ss2[l].mean(axis=1).sum() / ss2[b].mean(axis=1).sum(), 3)))
print(pd.DataFrame(rows).to_string(index=False))
b, l = W['primary 12-14 v 22-24']
print("\nprimary window, counties in EoE / SE / SW:")
cc = pd.DataFrame({'base': pc[b].mean(axis=1), 'late': pc[l].mean(axis=1)}); cc['ratio'] = cc.late / cc.base
print(cc.loc[['East of England', 'South East', 'South West']].round(2).to_string())
print("\nother regions' counties, ratio summary (base >= 5):")
oth = cc.drop(index=['East of England', 'South East', 'South West', 'Unknown'], level=0)
print(oth[oth.base >= 5].round(2).sort_values('ratio').to_string())

# ---- R4 base-matched ----
print("\n== R4 EoE counties v base-matched non-EoE English counties (primary) ==")
non = cc.drop(index=['East of England', 'Unknown'], level=0); non = non[non.base > 0]
rows = []
for c, r in cc.loc['East of England'].iterrows():
    if r.base < 5: continue
    m = non[(non.base >= 0.5 * r.base) & (non.base <= 1.5 * r.base)]
    rows.append(dict(county=c, base=round(r.base, 1), ratio=round(r.ratio, 2), matched=len(m), matched_median=round(m.ratio.median(), 2), below=bool(r.ratio < m.ratio.median())))
r4 = pd.DataFrame(rows); print(r4.to_string(index=False)); print("R4 majority below:", bool(r4.below.sum() > len(r4) / 2), f"({r4.below.sum()} of {len(r4)})")

# ---- R5 exploratory ----
print("\n== R5 exploratory scale ==")
o, R = res['primary 12-14 v 22-24']
print("Poisson z (exploratory, overdispersed):", o.z_expl.round(1).to_dict())
eb = non.base.values; el = non.late.values; ebase = o.loc['East of England', 'base']; er = o.loc['East of England', 'ratio']
acc = []; tries = 0
while len(acc) < 10000 and tries < 5_000_000:
    tries += 1; sz = rng.integers(3, 20); idx = rng.choice(len(eb), sz, replace=False); gb = eb[idx].sum()
    if 0.8 * ebase <= gb <= 1.2 * ebase: acc.append(el[idx].sum() / gb)
acc = np.array(acc)
print(f"base-matched random groups of non-EoE counties: {len(acc)} accepted (tries {tries}); share with ratio <= EoE {er:.3f}: {(acc <= er).mean()*100:.2f}%; 2.5th pct {np.percentile(acc,2.5):.3f}")

# Unknown-excluded denominator sensitivity
print("\nUnknown sensitivity: EoE share primary with Unknown removed from national:",
      round(o.loc['East of England', 'base'] / (nat[b].mean() - t2.loc['Unknown', b].mean()) * 100, 2), "->",
      round(o.loc['East of England', 'late'] / (nat[l].mean() - t2.loc['Unknown', l].mean()) * 100, 2))
