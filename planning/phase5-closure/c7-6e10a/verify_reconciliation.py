"""E10A: exact inventory coverage; no general scientific promotion."""
from pathlib import Path
import csv, hashlib, json
D=Path(__file__).resolve().parent
ROOT=D.parents[2]
P=D.parent
def read(p):
    with p.open(encoding='utf-8',newline='') as f:return list(csv.DictReader(f,delimiter='\t'))
def need(ok,msg):
    if not ok:raise SystemExit('FAIL: '+msg)
def blob(p):
    b=p.read_bytes()
    return hashlib.sha1(b'blob '+str(len(b)).encode()+b'\0'+b).hexdigest()
a=read(P/'v0.1.0/REQUIREMENTS.tsv')
r=read(D/'REQUIREMENT_RECONCILIATION.tsv')
need(len(a)==len(r)==287 and len({x['id'] for x in r})==287,'requirement coverage')
for x,y in zip(a,r):
    need((x['id'],x['original_obligation'],x['closure_stage'])==(y['id'],y['obligation'],y['owner_stage']),'authority '+x['id'])
    p=next(z for z in read(ROOT/y['prior_record']) if z['id']==x['id'])
    need(p['disposition']==y['prior_disposition'],'prior disposition '+x['id'])
    need(y['final_disposition']==('ORIGINAL_PHASE6_BOUNDARY_NO_NEW_AUTHORIZATION' if x['closure_stage']=='Phase6' else 'REVIEW_REQUIRED_NO_GENERAL_PROMOTION'),'no promotion '+x['id'])
need(sum(x['owner_stage']=='Phase6' for x in r)==8,'authorized phase6 boundaries')
g=read(D/'GENERAL_GAP_REVIEW.tsv')
old=read(P/'c7-5/GENERAL_GAP_REGISTER.tsv')
need(len(g)==len(old)==14 and {x['id'] for x in g}=={x['id'] for x in old},'general gap coverage')
for x in g:
    need((ROOT/x['scope_record']).is_file() and x['residual_obligation'] and x['decision']=='SCOPED_EVIDENCE_ONLY_EXPLICIT_SCOPE_DECISION_REQUIRED','scope '+x['id'])
o=read(D/'CURRENT_OWNERSHIP.tsv'); prior={x['path']:x for x in read(P/'c7-5/COMPONENT_OWNERSHIP.tsv')}
need(len(o)==len(prior)==129 and {x['path'] for x in o}==set(prior)=={p.relative_to(ROOT).as_posix() for p in (ROOT/'SimLang/R').glob('*.R')},'ownership coverage')
for x in o:
    p=prior[x['path']]
    need(x['candidate_blob']==blob(ROOT/x['path']) and x['prior_blob']==p['current_blob'] and x['components']==p['logical_components'],'ownership '+x['path'])
    need(x['delta']==('UNCHANGED' if x['prior_blob']==x['candidate_blob'] else 'CHANGED'),'delta')
z=read(D/'ARCHITECTURE_GATE_REVIEW.tsv');v=read(P/'c7-5/ARCHITECTURE_RECONCILIATION.tsv')
need(len(z)==len(v)==88,'architecture coverage')
for x,y in zip(z,v):
    need((x['gate'],x['requirement'],x['prior_disposition'])==(y['gate'],y['requirement'],y['C7_disposition']) and x['review']=='FINAL_GATE_REVIEW_PENDING','architecture '+x['gate'])
p=read(D/'PROGRAM_GATE_REVIEW.tsv');v=read(P/'c7-4/PROGRAM_GATE_RECONCILIATION.tsv')
need(len(p)==len(v)==91,'program gates')
for x,y in zip(p,v):
    need(json.loads(x['prior_row'])==y and x['review']=='RETAIN_PRIOR_GATE_FINAL_EVIDENCE_REVIEW_PENDING','program gate')
print('C7.6E10A STATIC INVENTORY PASS: 287 requirements, 14 general gaps, 129 ownership paths, 88 architecture gates, 91 program gates; no scope promotion')
