# -*- coding: utf-8 -*-
"""Age and Ageing 双盲合规改造：英式拼写 + 单通讯作者 + alt text + 附录目录 + 匿名版生成
一次性迁移脚本（已执行）；保留作变更记录。重复运行会因 assert 失败而中止，属预期行为。"""
import io, re, os

BASE = r"D:\CHARLS\主观客观IC联合轨迹研究\主客观IC联合轨迹研究\新稿"
SRC = os.path.join(BASE, "manuscript_v2.md")
t = io.open(SRC, encoding="utf-8").read()

# ---------- 1. 记录版：单通讯作者（期刊不允许共同通讯） ----------
old = ('**Co-corresponding authors**: Dongsheng Fan, Department of Neurology, Peking University Third Hospital, '
       '49 Huayuan North Road, Haidian District, Beijing 100191, China (dsfan@sina.com); Yu Fu, Department of Neurology, '
       'Peking University Third Hospital, 49 Huayuan North Road, Haidian District, Beijing 100191, China (lilac_fu@126.com)')
new = ('**Corresponding author**: Yu Fu, Department of Neurology, Peking University Third Hospital, '
       '49 Huayuan North Road, Haidian District, Beijing 100191, China (lilac_fu@126.com)')
assert old in t; t = t.replace(old, new)

old = ('Drs Fan and Fu, as co–corresponding authors, had full access to all the data in the study and take responsibility '
       'for the integrity of the data and the accuracy of the data analysis.')
new = ('Dr Fu, as corresponding author, had full access to all the data in the study and takes responsibility '
       'for the integrity of the data and the accuracy of the data analysis.')
assert old in t; t = t.replace(old, new)

# ---------- 2. 记录版：资助格式按期刊规范（方括号 + 作者首字母） ----------
old = ('project (grant WKZX2023CZ0303) of the Medical and Health Science and Technology Development Research Center, '
       "National Health Commission of the People's Republic of China (to Dr Fu).")
new = ('project [grant number WKZX2023CZ0303] of the Medical and Health Science and Technology Development Research Center, '
       "National Health Commission of the People's Republic of China to YF.")
assert old in t; t = t.replace(old, new)

# ---------- 3. 英式拼写（仅 References 之前的正文；CRediT 术语、WHO、funder 专名除外） ----------
idx = t.find('## References')
assert idx > 0
head, refs = t[:idx], t[idx:]
pairs = [
    ('Harmonized', 'Harmonised'), ('harmonizable', 'harmonisable'), ('harmonized', 'harmonised'),
    ('Standardized', 'Standardised'), ('standardization', 'standardisation'), ('standardized', 'standardised'),
    ('generalization', 'generalisation'), ('maximize', 'maximise'), ('hypothesizing', 'hypothesising'),
    ('Aging', 'Ageing'), ('aging', 'ageing'),
]
for a, b in pairs:
    head = re.sub(r'(?<![A-Za-z])' + re.escape(a) + r'(?![A-Za-z])', b, head)
# 恢复官方数据产品专名（USC Gateway 产品名为美式拼写）
head = head.replace('Harmonised CHARLS', 'Harmonized CHARLS').replace('Harmonised ELSA', 'Harmonized ELSA')
t = head + refs

# ---------- 4. 图注下加 Alt text（Figure Legends 区） ----------
old = '**Figure 1.** STROBE participant flow for the three cohorts, with stepwise exclusion counts and reasons.'
new = (old + '\n\nAlt text: Flow diagram showing, for each of the three cohorts (CHARLS, HRS and ELSA), '
       'the number of participants assessed at the baseline wave and excluded step by step with reasons, '
       'down to the final analytic sample.')
assert old in t; t = t.replace(old, new)

old = ('**Figure 2.** Forest plot of pooled model-3 hazard ratios for incident ADL and IADL difficulty by joint '
       'trajectory group (reference: stable), with cohort-specific estimates and heterogeneity statistics; '
       '95% prediction intervals are reported for ADL outcomes only; for IADL outcomes (k = 2 cohorts) '
       'the prediction interval is not interpretable and is shown as —.')
new = (old + '\n\nAlt text: Forest plot with two panels (incident ADL difficulty and incident IADL difficulty). '
       'Each panel shows hazard ratios with 95% confidence intervals for subjective-only, objective-only and '
       'concordant decline versus the stable group: squares for cohort-specific estimates and diamonds for '
       'random-effects pooled estimates, with I-squared statistics and 95% prediction intervals where interpretable.')
assert old in t; t = t.replace(old, new)

# ---------- 5. 文末加补充材料（附录）目录 ----------
contents = '''
---

## Supplementary Appendix Contents

Supplementary data accompany this manuscript as one consolidated file (Appendix 1: supplementary methods and tables), containing: eMethods; eTable 1 (HRS half-sample selection); eTable 1b (CHARLS and ELSA selection); eTable 2a–2k (robustness and sensitivity analyses); eTable 3 (composition of decline patterns); eTable 4 (domain-matched cognition sub-analysis). A completed STROBE checklist is uploaded as a separate supplementary data item.
'''
assert not t.endswith('\n\n\n')
t = t.rstrip('\n') + '\n' + contents
io.open(SRC, 'w', encoding='utf-8').write(t)
print('record version updated OK')

# ---------- 6. 匿名评审版 ----------
a = t
# 6.1 删除作者区块（题名之后到 '---' 之间的署名行、并列一作、单位、通讯作者）
lines = a.split('\n')
out = []
skip_patterns = [
    '**Yong Chen, MD, PhD',
    'Yong Chen and Gan Zhang contributed equally',
    '¹ Department of Neurology, Peking University Third Hospital',
    '**Corresponding author**: Yu Fu',
]
for ln in lines:
    if any(ln.startswith(p) for p in skip_patterns):
        continue
    out.append(ln)
a = '\n'.join(out)

# 6.2 OSF DOI 匿名化（Methods 与 Article Information 两处）
old = 'The analysis plan was retrospectively registered on the Open Science Framework (DOI: 10.17605/OSF.IO/FX5GN).'
new = ('The analysis plan was retrospectively registered on the Open Science Framework '
       '([registration DOI withheld for double-anonymous review; to be reinstated upon acceptance]).')
assert a.count(old) == 2; a = a.replace(old, new)

# 6.3 GitHub 代码链接匿名化
old = 'Analysis code is publicly available at https://github.com/ronaldchen1985/ic-trajectories-three-cohorts.'
new = ('Analysis code is publicly available at an Open Science Framework repository '
       '([anonymised view-only link to be inserted before submission; the public repository link will be reinstated upon acceptance]).')
assert old in a; a = a.replace(old, new)

# 6.4 删除 CRediT 贡献段
i0 = a.find('**Author Contributions (CRediT)**')
i1 = a.find('**Funding/Support**')
assert 0 < i0 < i1
a = a[:i0] + a[i1:]

# 6.5 匿名版资助声明去掉个人指向
old = "National Health Commission of the People's Republic of China to YF."
new = "National Health Commission of the People's Republic of China."
assert old in a; a = a.replace(old, new)

AN = os.path.join(BASE, 'manuscript_v2_anonymised.md')
io.open(AN, 'w', encoding='utf-8').write(a)
print('anonymised version saved OK')

# ---------- 7. 自检 ----------
checks = [
    ('record: no co-corresponding', 'co–corresponding' not in t and 'Co-corresponding' not in t),
    ('record: Ageing title', 'Three National Ageing Cohorts' in t),
    ('record: harmonised', 'harmonised' in t and 'harmonized' not in head.replace('Harmonized','Harmonised')),
    ('record: alt text x2', t.count('Alt text:') == 2),
    ('record: appendix contents', 'Supplementary Appendix Contents' in t),
    ('anon: no author names', 'Yong Chen' not in a and 'lilac_fu' not in a and 'dsfan' not in a),
    ('anon: no github user', 'ronaldchen1985' not in a),
    ('anon: no OSF DOI', 'FX5GN' not in a),
    ('anon: no CRediT', 'CRediT' not in a),
    ('anon: no personal funding', 'to YF' not in a),
    ('anon: AI disclosure kept', 'AI-Use Disclosure' in a),
    ('anon: ethics kept', '**Ethics**' in a),
]
for name, ok in checks:
    print(('PASS' if ok else 'FAIL'), name)
assert all(ok for _, ok in checks)
