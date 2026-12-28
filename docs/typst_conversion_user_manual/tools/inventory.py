"""List the input-line codes the Word manual defines, per section.

Usage: python3 -I inventory.py <unzipped docx>/word/document.xml
Prints section | table fragments | code count: codes, then duplicate codes and
references to codes that are never defined. Standard library only.
Sections ending in " ?" are ordinary tables with numbers in the first column.
"""
import sys,re
import xml.etree.ElementTree as E
from collections import OrderedDict,Counter
W='{http://schemas.openxmlformats.org/wordprocessingml/2006/main}'
b=E.parse(sys.argv[1]).getroot()[0]
tx=lambda p:''.join(x.text or '' for x in p.iter(W+'t'))
C=re.compile(r'^:?((?:FR|ET|OC|VS|SM|BK|SY|CM|MNFC|MNFN|MNP|MN|ME|PR|EP|BC)\d+[a-z]?):?$')
sec='';d=OrderedDict();alltext=[];ntab=Counter()
for el in b:
    if el.tag==W+'p':
        s=el.find(W+'pPr/'+W+'pStyle')
        if s is not None and s.get(W+'val').startswith('Heading') and tx(el).strip(): sec=tx(el)[:45]
        alltext.append((sec,tx(el)))
    elif el.tag==W+'tbl':
        ntab[sec]+=1
        for r in el.findall(W+'tr'):
            cs=r.findall(W+'tc')
            for p in cs[0].iter(W+'p'):
                m=C.match(tx(p).strip())
                if m: d.setdefault(sec,[]).append(m[1])
                elif tx(p).strip() and re.search(r'\d',tx(p)): d.setdefault(sec+' ?',[]).append(tx(p).strip()[:30])
            for c in cs[1:]:
                for p in c.iter(W+'p'): alltext.append((sec,tx(p)))
defs=[c for k,v in d.items() if not k.endswith('?') for c in v]
for k,v in d.items(): print(f'{k} | tables {ntab[k]} | {len(v)}:',' '.join(v))
print('TOTAL',len(defs),'dups',[c for c,n in Counter(defs).items() if n>1])
ref=re.compile(r'\b((?:FR|ET|OC|VS|SM|BK|SY|CM|MN|ME|PR|EP|BC)\d+[a-z]?)\b')
n=0;dang=Counter()
for s,t in alltext:
    for m in ref.findall(t):
        n+=1
        if m not in defs: dang[(m,s,t[:90])]+=1
print('refs',n); [print('  dangling',k) for k in dang]
