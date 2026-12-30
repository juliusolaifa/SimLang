from pathlib import Path
import csv
D=Path(__file__).resolve().parent; P=D.parent; ROOT=D.parents[2]
def read(p):
    with p.open(encoding='utf-8',newline='') as f:return list(csv.DictReader(f,delimiter='\t'))
def need(ok,msg):
    if not ok:raise SystemExit('FAIL: '+msg)
def evidence(x):
    need((ROOT/x['evidence']).is_file(),'missing evidence '+x['evidence'])
r=read(D/'REQUIREMENT_DECISIONS.tsv'); old=read(P/'c7-6e10a/REQUIREMENT_RECONCILIATION.tsv')
need(len(r)==len(old)==287 and len({x['id'] for x in r})==287,'requirements')
for x,y in zip(r,old):
    need((x['id'],x['obligation'],x['prior_disposition'])==(y['id'],y['obligation'],y['prior_disposition']),'authority '+x['id']); evidence(x)
    if y['owner_stage']=='Phase6':need(x['candidate_review']=='RETAIN_ORIGINAL_PHASE6_BOUNDARY','boundary')
    else:need(x['candidate_review']!='RETAIN_ORIGINAL_PHASE6_BOUNDARY','unauthorized transfer')
    if y['prior_disposition']=='GENERAL_GAP_OPEN':need(x['candidate_review']=='SCOPED_EVIDENCE_GENERAL_OBLIGATION_OPEN' and x['approval']=='EXPLICIT_SCOPE_APPROVAL_REQUIRED_FOR_FREEZE','general gap')
s=read(D/'SCOPE_DECISIONS_REQUIRED.tsv')
g=read(P/'c7-5/GENERAL_GAP_REGISTER.tsv')
need(len(s)==15 and {x['id'] for x in s}=={x['id'] for x in g}|{'RP09_TERMINAL'},'scope record')
for x in s:
    evidence(x);need(x['approval']=='PENDING' and x['open_obligation'] and x['targeted_completion_if_required'],'scope approval')
a=read(D/'ARCHITECTURE_DECISIONS.tsv'); old=read(P/'c7-5/ARCHITECTURE_RECONCILIATION.tsv')
need(len(a)==len(old)==88,'architecture gates')
for x,y in zip(a,old):
    need((x['gate'],x['requirement'],x['prior_disposition'])==(y['gate'],y['requirement'],y['C7_disposition']),'architecture authority'); evidence(x)
    if x['gate'] in ('TG16','MG07'):need(x['candidate_review']=='FREEZE_BLOCKED_PENDING_SCOPE_AND_FINAL_CHECK','freeze gate')
p=read(D/'PROGRAM_DECISIONS.tsv');old=read(P/'c7-4/PROGRAM_GATE_RECONCILIATION.tsv')
need(len(p)==len(old)==91,'program gates')
for x,y in zip(p,old):
    need((x['program'],x['gate'],x['prior_disposition'])==(y['program'],y['gate'],y['disposition']),'program authority');evidence(x)
    if y['disposition']=='UNRESOLVED_IN_SCOPE_CANDIDATE' and x['program']=='RP09':need(x['candidate_review']=='ACTUAL_LATER_LOOK_SUPPORTED_TERMINAL_OPEN','terminal')
print('C7.6E10C STATIC APPLICABILITY RECORD PASS: 287 requirements; 88 architecture gates; 91 program gates; 15 pending scope decisions; no freeze authorization')
