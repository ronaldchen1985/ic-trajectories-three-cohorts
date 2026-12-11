# -*- coding: utf-8 -*-
"""P1-3: T0 波协变量提取 (CHARLS W1 / HRS W8 / ELSA W2)
产出: data/covar_t0_CHARLS.csv / covar_t0_HRS.csv / covar_t0_ELSA.csv
列定义与 T1 版 covar_extract.py 完全一致, 仅波次前缀改为 T0 波。
CHARLS urban 为时间不变属性(2011 NBS城乡), 直接沿用 T1 版取值。
"""
import pyreadstat, pandas as pd, numpy as np, os
os.chdir(os.path.dirname(os.path.abspath(__file__)))
RAW = 'data_raw_t0'
DIS = ['hibpe', 'diabe', 'cancre', 'lunge', 'hearte', 'stroke']

def comorb(df, w):
    cols = [f'r{w}{d}' for d in DIS]
    got = [c for c in cols if c in df.columns]
    if not got: return pd.Series(np.nan, index=df.index)
    sub = df[got].apply(pd.to_numeric, errors='coerce')
    sub = (sub == 1).astype(float).where(sub.notna())
    return sub.sum(axis=1).where(sub.notna().any(axis=1))

def mstat_bin(s):
    v = pd.to_numeric(s, errors='coerce')
    return v.isin([1, 2]).astype(float).where(v.notna())

def bin01(s):
    v = pd.to_numeric(s, errors='coerce')
    return (v == 1).astype(float).where(v.notna())

# ---------- CHARLS T0 = W1 ----------
h, _ = pyreadstat.read_dta(os.path.join(RAW, 'H_CHARLS_D_Data.dta'),
    usecols=['ID', 'r1mstat', 'r1shlta', 'r1smokev', 'r1smoken', 'r1drinkev',
             'r1hibpe', 'r1diabe', 'r1cancre', 'r1lunge', 'r1hearte', 'r1stroke'])
h.columns = [c.lower() for c in h.columns]
C = pd.DataFrame({
    'id': h['id'].astype(str), 'married': mstat_bin(h['r1mstat']),
    'smokev': bin01(h['r1smokev']), 'smoken': bin01(h['r1smoken']),
    'drink': bin01(h['r1drinkev']), 'shlta': pd.to_numeric(h['r1shlta'], errors='coerce'),
})
C['ncomor'] = comorb(h, 1)
print('CHARLS T0 covar:', C.shape)

# ---------- HRS T0 = W8 ----------
_, mr = pyreadstat.read_sav(os.path.join(RAW, 'randhrs1992_2022v2.sav'), metadataonly=True)
have = {c.upper() for c in mr.column_names}
want = ['HHID', 'PN', 'R8MSTAT', 'R8SHLT', 'R8SMOKEV', 'R8SMOKEN', 'R8DRINK'] + \
       [f'R8{d.upper()}' for d in DIS if f'R8{d.upper()}' in have]
print('HRS T0 want:', want)
r, _ = pyreadstat.read_sav(os.path.join(RAW, 'randhrs1992_2022v2.sav'), usecols=want)
r.columns = [c.lower() for c in r.columns]
r['id'] = r['hhid'].astype('Int64').astype(str) + '-' + r['pn'].astype('Int64').astype(str).str.zfill(3)
H = pd.DataFrame({
    'id': r['id'], 'married': mstat_bin(r['r8mstat']),
    'smokev': bin01(r['r8smokev']), 'smoken': bin01(r['r8smoken']),
    'drink': bin01(r['r8drink']), 'shlta': pd.to_numeric(r['r8shlt'], errors='coerce'),
})
H['ncomor'] = comorb(r, 8)
print('HRS T0 covar:', H.shape)

# ---------- ELSA T0 = W2 ----------
g, _ = pyreadstat.read_dta(os.path.join(RAW, 'gh_elsa_h.dta'),
    usecols=['idauniq', 'r2mstat', 'r2smokev', 'r2smoken', 'r2drink',
             'r2hibpe', 'r2diabe', 'r2cancre', 'r2lunge', 'r2hearte', 'r2stroke'])
g.columns = [c.lower() for c in g.columns]
g['id'] = pd.to_numeric(g['idauniq'], errors='coerce').astype('Int64').astype(str)
E = pd.DataFrame({
    'id': g['id'], 'married': mstat_bin(g['r2mstat']),
    'smokev': bin01(g['r2smokev']), 'smoken': bin01(g['r2smoken']),
    'drink': bin01(g['r2drink']),
})
E['ncomor'] = comorb(g, 2)
w2, _ = pyreadstat.read_dta(os.path.join(RAW, 'wave_2_core_data_v4.dta'),
    usecols=['idauniq', 'Hehelf'])
w2['id'] = pd.to_numeric(w2['idauniq'], errors='coerce').astype('Int64').astype(str)
w2['shlta'] = pd.to_numeric(w2['Hehelf'], errors='coerce')
w2.loc[~w2['shlta'].isin([1, 2, 3, 4, 5]), 'shlta'] = np.nan
E['shlta'] = E['id'].map(w2.drop_duplicates('id').set_index('id')['shlta'])
print('ELSA T0 covar:', E.shape, 'shlta覆盖=', E.shlta.notna().mean().round(2))

# ---------- urban (时间不变, 沿用 T1 版) ----------
for nm, df in [('CHARLS', C), ('HRS', H), ('ELSA', E)]:
    t1 = pd.read_csv(f'data/covar_{nm}.csv', usecols=['id'] + (['urban'] if nm == 'CHARLS' else []), dtype={'id': str})
    if nm == 'CHARLS':
        df['urban'] = df['id'].map(t1.set_index('id')['urban'])
    df.to_csv(f'data/covar_t0_{nm}.csv', index=False)
    print(nm, 'T0 缺失率(%):', (df.isna().mean() * 100).round(1).to_dict())
