# -*- coding: utf-8 -*-
"""域匹配认知子分析: 提取 T0/T1 自评记忆 (slfmem)
CHARLS W1/W3 = r1/r3slfmem; HRS W8/W10 = R8/R10SLFMEM; ELSA W2/W4 = r2/r4slfmem
统一反向编码为 越高越好 (6-x), 输出 data/slfmem_<coh>.csv: id, slfmem_t0, slfmem_t1
"""
import pyreadstat, pandas as pd, numpy as np, os
os.chdir(os.path.dirname(os.path.abspath(__file__)))
RAW = 'data_raw_t0'

def clean(s):
    v = pd.to_numeric(s, errors='coerce')
    v = v.where(v.isin([1, 2, 3, 4, 5]))
    return 6 - v  # 1=excellent..5=poor -> 越高越好

# CHARLS
h, _ = pyreadstat.read_dta(os.path.join(RAW, 'H_CHARLS_D_Data.dta'),
    usecols=['ID', 'r1slfmem', 'r3slfmem'])
h.columns = [c.lower() for c in h.columns]
C = pd.DataFrame({'id': h['id'].astype(str),
                  'slfmem_t0': clean(h['r1slfmem']), 'slfmem_t1': clean(h['r3slfmem'])})
print('CHARLS slfmem 覆盖 T0/T1:', C.slfmem_t0.notna().mean().round(2), C.slfmem_t1.notna().mean().round(2))
C.to_csv('data/slfmem_CHARLS.csv', index=False)

# HRS
r, _ = pyreadstat.read_sav(os.path.join(RAW, 'randhrs1992_2022v2.sav'),
    usecols=['HHID', 'PN', 'R8SLFMEM', 'R10SLFMEM'])
r.columns = [c.lower() for c in r.columns]
H = pd.DataFrame({'id': r['hhid'].astype('Int64').astype(str) + '-' + r['pn'].astype('Int64').astype(str).str.zfill(3),
                  'slfmem_t0': clean(r['r8slfmem']), 'slfmem_t1': clean(r['r10slfmem'])})
print('HRS slfmem 覆盖 T0/T1:', H.slfmem_t0.notna().mean().round(2), H.slfmem_t1.notna().mean().round(2))
H.to_csv('data/slfmem_HRS.csv', index=False)

# ELSA
g, _ = pyreadstat.read_dta(os.path.join(RAW, 'gh_elsa_h.dta'),
    usecols=['idauniq', 'r2slfmem', 'r4slfmem'])
g.columns = [c.lower() for c in g.columns]
E = pd.DataFrame({'id': pd.to_numeric(g['idauniq'], errors='coerce').astype('Int64').astype(str),
                  'slfmem_t0': clean(g['r2slfmem']), 'slfmem_t1': clean(g['r4slfmem'])})
print('ELSA slfmem 覆盖 T0/T1:', E.slfmem_t0.notna().mean().round(2), E.slfmem_t1.notna().mean().round(2))
E.to_csv('data/slfmem_ELSA.csv', index=False)
print('saved data/slfmem_*.csv')
