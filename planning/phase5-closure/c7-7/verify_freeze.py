from pathlib import Path
import csv, hashlib, subprocess
D=Path(__file__).resolve().parent
ROOT=D.parents[2]
def need(ok,msg):
    if not ok: raise SystemExit('FAIL: '+msg)
def read(p):
    with p.open(encoding='utf-8',newline='') as f:
        return list(csv.DictReader(f,delimiter='\t'))
def git(*a):
    return subprocess.check_output(['git','-C',str(ROOT),*a],text=True)
b=read(D/'PACKAGE_BLOBS.tsv')
actual={}
for line in git('ls-tree','-r','HEAD','SimLang').splitlines():
    meta,path=line.split('\t',1); mode,kind,sha=meta.split()
    need(kind=='blob','unexpected package tree object')
    actual[path]=(mode,sha)
need(len(b)==len(actual)==256,'package blob count')
need({x['path']:(x['mode'],x['git_blob']) for x in b}==actual,'package blob identity')
m=ROOT/'SimLang/inst/provenance/integrated-source.sha256'
need(hashlib.sha256(m.read_bytes()).hexdigest()=='95f66a430d71ab7922c9e737c00dba51d90494cba680c6b1286ab8cdb59cb353','manifest')
r=read(D/'FINAL_QUALIFICATION.tsv')
matrix=read(D.parent/'c7-6f/REGRESSION_MATRIX.tsv')
need(len(r)==14 and [x['suite'] for x in r]==[x['suite'] for x in matrix],'final suite identities')
need(sum(int(x['assertions']) for x in r)==1670,'assertion total')
for x in r:
    expected='bf0602f5539ab35ed1cbd0ce18a90a35ad31f45b' if x['suite']=='c7-final-package' else 'c0e054376b8f339d8877a9e160db4516f92bd51c'
    need(x['qualified_commit']==expected and x['version']=='0.0.0.9196' and x['result']=='PASS','receipt identity')
s=read(D/'RETAINED_OBLIGATIONS.tsv')
old=read(D.parent/'c7-6e10c/SCOPE_DECISIONS_REQUIRED.tsv')
need(len(s)==len(old)==15,'retained scope count')
for x,y in zip(s,old):
    need(all(x[k]==v for k,v in y.items() if k!='approval'),'retained scope altered')
    need(x['approval']=='APPROVED_SCOPED_BASELINE_ONLY' and x['freeze_disposition']=='OPEN_RETAINED_FOR_PRE_PHASE6_REVIEW','scope incorrectly closed')
    need((ROOT/x['evidence']).is_file(),'missing retained evidence')
p=read(D/'AUTHORIZED_PHASE6_BOUNDARIES.tsv')
old=read(D.parent/'c7-6e10c/REQUIREMENT_DECISIONS.tsv')
need(len(p)==8 and {x['id'] for x in p}=={x['id'] for x in old if x['candidate_review']=='RETAIN_ORIGINAL_PHASE6_BOUNDARY'},'original phase6 boundaries')
need(all(x['decision']=='ORIGINAL_BOUNDARY_UNCHANGED_PHASE6_ENTRY_NOT_AUTHORIZED' for x in p),'phase6 authorization')
g=read(D/'MANDATORY_GATE_DISPOSITION.tsv')
need([x['item'] for x in g]==['M%02d'%i for i in range(1,9)],'mandatory review completeness')
need(g[-1]['decision']=='SCOPED_BASELINE_FREEZE_APPROVED','freeze decision')
print('C7.7 STATIC FREEZE RECORD PASS: 256 identical package blobs; 14 suite receipts; 1670 assertions; 15 open obligations; 8 original Phase6 boundaries; scoped baseline only')
