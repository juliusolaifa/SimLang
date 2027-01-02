#!/usr/bin/env python3
"""Read-only original-binding recovery assessment of one trusted local M1 store.

Does not import native authority, dispatch tasks, reopen a writer, recover an
active attempt, or permit a new generation. Digest verification is not a
signature and is only meaningful within the adopted trusted-local profile.
"""
from __future__ import annotations
import argparse
from contextlib import ExitStack
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import stat
import subprocess
import sys

MAX_JSON = 2 * 1024 * 1024
MAX_RECORDS = 1024
MAX_REGRESSION_RECORDS = 4096
MAX_CANONICAL = 4 * 1024 * 1024
MAX_DEPTH = 256
CELL_FIELDS = (
    'scenario', 'evaluation_name', 'evaluation_revision', 'operation',
    'population', 'denominator_policy', 'missing_operands', 'declared_units',
    'known_eligible', 'known_ineligible', 'unknown_eligibility',
    'available_operands', 'available_references', 'committed_evaluations',
    'available_contributions', 'pending_evaluations', 'unavailable_contributions',
    'missing_mandatory_contributions', 'status', 'reason', 'denominator',
    'value', 'uncertainty', 'mcse', 'nominal_calibration_qualified',
)

class Refusal(Exception):
    def __init__(self, code: str, detail: str):
        self.code, self.detail = code, detail
        super().__init__(f'{code}: {detail}')

def need(ok, code, detail):
    if not ok:
        raise Refusal(code, detail)

def pairs(items):
    out = {}
    for key,value in items:
        need(key not in out, 'RECOVERY_JSON_DUPLICATE', 'duplicate object key')
        out[key] = value
    return out

def parse(raw: bytes) -> dict:
    need(0 < len(raw) <= MAX_JSON, 'RECOVERY_RECORD_SIZE', 'record size exceeds qualification limit')
    try:
        obj = json.loads(raw, object_pairs_hook=pairs, parse_constant=lambda _: (_ for _ in ()).throw(ValueError('nonfinite')))
    except (UnicodeError, ValueError, json.JSONDecodeError) as error:
        raise Refusal('RECOVERY_JSON', str(error)) from error
    need(isinstance(obj,dict) and set(obj) == {'identity','descriptor'} and isinstance(obj['descriptor'],dict),
         'RECOVERY_ENVELOPE', 'exact envelope fields required')
    ident = obj['identity']
    need(isinstance(ident,str) and re.fullmatch('[0-9a-f]{64}',ident) is not None,
         'RECOVERY_ENVELOPE', 'invalid identity')
    return obj

def frame(content: bytes) -> bytes:
    return len(content).to_bytes(8, 'big') + content

def canonical(value, depth=0) -> bytes:
    need(depth <= MAX_DEPTH, 'RECOVERY_DEPTH', 'canonical record exceeds depth bound')
    if value is None: return b'\x00'
    if isinstance(value,bool): return bytes((1,int(value)))
    if isinstance(value,int):
        need(0 <= value <= (1<<64)-1,'RECOVERY_INTEGER','JSON integer exceeds the native usize carrier')
        return b'\x02'+frame(str(value).encode())
    if isinstance(value,str): return b'\x03'+frame(value.encode('utf-8'))
    if isinstance(value,list):
        return b'\x05'+len(value).to_bytes(8,'big')+b''.join(canonical(x,depth+1) for x in value)
    if isinstance(value,dict):
        parts = [frame(k.encode())+canonical(v,depth+1) for k,v in sorted(value.items(),key=lambda x:x[0].encode())]
        return b'\x06'+len(value).to_bytes(8,'big')+b''.join(parts)
    raise Refusal('RECOVERY_CARRIER','unsupported native JSON carrier')

def identity(domain: str, descriptor: dict) -> str:
    need(re.fullmatch(r'[A-Za-z0-9._/-]{1,128}',domain) is not None,
         'RECOVERY_DOMAIN', 'invalid identity domain')
    body=b'SimLang-Canonical-v1\x00'+frame(domain.encode())+canonical(descriptor)
    need(len(body) <= MAX_CANONICAL,'RECOVERY_CANONICAL_SIZE','identity source exceeds native bound')
    return hashlib.sha256(body).hexdigest()

def domain(name, d):
    fixed={
        'ROOT.json':'simlang/occurrence/root-owner/v1',
        'OWNER.json':'simlang/occurrence/owner/v1',
        'REGISTRATION.json':'simlang/occurrence/registration/v1',
        'SCHEDULE.json':'simlang/serial/schedule/v1',
        'SERIAL-RECONCILIATION.json':'simlang/serial/reconciliation/v1',
        'EVALUATION-PLAN.json':'simlang/evaluation/bound-plan/v1',
    }
    if name in fixed:return fixed[name]
    matches=[
        (r'UNIT-\d{6}-RECONCILIATION.json','simlang/serial/unit-reconciliation/v1'),
        (r'UNIT-\d{6}-BEGIN.json','simlang/occurrence/begin/v1'),
        (r'UNIT-\d{6}-CANDIDATE.json','simlang/invocation/generator-candidate/v1'),
        (r'UNIT-\d{6}-COMMIT.json','simlang/commitment/cut/v1'),
        (r'UNIT-\d{6}-CONSUMER-\d{6}-BEGIN.json','simlang/consumer/begin/v1'),
        (r'UNIT-\d{6}-CONSUMER-\d{6}-CANDIDATE.json','simlang/consumer/candidate/v1'),
        (r'UNIT-\d{6}-CONSUMER-\d{6}-COMMIT.json','simlang/consumer/commit/v1'),
        (r'EVALUATION-\d{6}-CANDIDATE.json','simlang/evaluation/candidate/v1'),
        (r'RECOVERY-\d{6}-INTENT.json','simlang/recovery/intent/v1'),
        (r'RECOVERY-\d{6}-COMMIT.json','simlang/recovery/commit/v1'),
    ]
    for pattern,label in matches:
        if re.fullmatch(pattern,name):return label
    if re.fullmatch(r'(?:EVALUATION-REGISTRATION|EVALUATION-\d{6}-(?:BEGIN|COMMIT)|UNIT-\d{6}-EVALUATION-CLOSURE|SNAPSHOT-\d{6}|REPORT-\d{6}).json',name):
        schema=d.get('schema')
        need(isinstance(schema,str) and re.fullmatch('[A-Za-z][A-Za-z0-9]{1,64}',schema),
             'RECOVERY_SCHEMA','invalid event schema')
        return 'simlang/evaluation/'+schema+'/v1'
    raise Refusal('RECOVERY_RECORD_NAME', f'unknown role {name}')

def read_fd(path: Path, max_bytes=MAX_JSON) -> tuple[bytes, os.stat_result]:
    need(not path.is_symlink(),'RECOVERY_SYMLINK',f'symlink refused: {path}')
    try:
        fd=os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_CLOEXEC)
    except OSError as e:
        raise Refusal('RECOVERY_FILE_IO', f'{path.name}: {e.strerror}') from e
    try:
        st=os.fstat(fd); published=os.lstat(path)
        need(stat.S_ISREG(st.st_mode) and st.st_nlink==1 and (st.st_mode & 0o777)==0o600,
             'RECOVERY_FILE_MODE',f'record must be single-link regular 0600: {path.name}')
        need((st.st_dev,st.st_ino,st.st_size)==(published.st_dev,published.st_ino,published.st_size),
             'RECOVERY_FILE_IDENTITY',f'file changed while opening: {path.name}')
        need(0<st.st_size<=max_bytes,'RECOVERY_RECORD_SIZE',f'file size invalid: {path.name}')
        with os.fdopen(fd,'rb',closefd=False) as f:
            raw=f.read(max_bytes+1)
        need(len(raw)==st.st_size,'RECOVERY_FILE_IDENTITY',f'file changed while reading: {path.name}')
        post=os.fstat(fd); end=os.lstat(path)
        need((st.st_dev,st.st_ino,st.st_size,st.st_mtime_ns)==(post.st_dev,post.st_ino,post.st_size,post.st_mtime_ns)==(end.st_dev,end.st_ino,end.st_size,end.st_mtime_ns),
             'RECOVERY_FILE_IDENTITY',f'file replaced or written while reading: {path.name}')
        return raw,st
    finally:
        os.close(fd)

def checked_dir(path: Path):
    try:
        st=os.lstat(path)
    except OSError as e:
        raise Refusal('RECOVERY_DIRECTORY', f'{path}: {e}') from e
    need(stat.S_ISDIR(st.st_mode) and (st.st_mode & 0o777)==0o700,
         'RECOVERY_DIRECTORY',f'private ordinary 0700 directory required: {path}')
    return st

def stamp(meta):
    return {'device':str(meta.st_dev),'inode':str(meta.st_ino)}

def read_record(path: Path) -> tuple[dict,bytes,os.stat_result]:
    raw,meta=read_fd(path)
    data=parse(raw)
    calculated=identity(domain(path.name,data['descriptor']),data['descriptor'])
    need(calculated==data['identity'],'RECOVERY_RECORD_HASH',f'identity mismatch {path.name}')
    return data,raw,meta

def read_inventory(directory: Path, max_records=MAX_RECORDS) -> dict[str,tuple[dict,bytes,os.stat_result]]:
    entries={}
    for p in directory.iterdir():
        need(len(entries)<max_records,'RECOVERY_INVENTORY_LIMIT','too many records')
        need(p.name.endswith('.json') and re.fullmatch(r'[A-Za-z0-9._-]+',p.name),
             'RECOVERY_UNEXPECTED_ENTRY',f'unexpected store entry {p.name}')
        entries[p.name]=read_record(p)
    return entries

def count_pattern(entries,regex):
    return sum(bool(re.fullmatch(regex,name)) for name in entries)

def verify_report(report,snapshot,request,request_id):
    rd=report['descriptor'];sd=snapshot['descriptor']
    need(rd['snapshot_identity']==snapshot['identity'], 'RECOVERY_REPORT_SNAPSHOT','wrong report snapshot link')
    need(rd['snapshot_version']==sd['version'], 'RECOVERY_REPORT_SNAPSHOT','snapshot version differs')
    need(rd['report_request_identity']==request_id, 'RECOVERY_REPORT_REQUEST','report request identity differs')
    cells=sd['cells'];tables=request['request']['tables']
    expect=[]
    scenarios=sorted(set(c['scenario'] for c in cells))
    for ix,cols in enumerate(tables,1):
        rows=[]
        for scenario in scenarios:
            these=[]
            for column in cols:
                matched=[c for c in cells if c['scenario']==scenario and c['evaluation_name']==column]
                need(len(matched)==1,'RECOVERY_REPORT_PROJECTION','ambiguous or absent original cell')
                cell=matched[0]
                projected={k:cell[k] for k in CELL_FIELDS}
                for key in ('target', 'method_producers', 'contribution_commits', 'quadratic_risk',
                            'hypothesis_truth', 'inference_eligibility', 'population_status',
                            'descriptive_complete_cohort_rate', 'descriptive_denominator'):
                    if key in cell: projected[key]=cell[key]
                these.append(projected)
            rows.append({'scenario':scenario,'cells':these})
        expect.append({'table_index':ix,'columns':cols,'rows':rows})
    need(rd['tables']==expect,'RECOVERY_REPORT_PROJECTION','requested aggregate tables differ from snapshot')
    for k in ('scientific_units_completed','evaluation_tasks_completed','completion'):
        need(rd[k]==sd[k],'RECOVERY_REPORT_PROJECTION',f'report {k} differs from snapshot')
    return sum(len(row['cells']) for t in expect for row in t['rows'])

def inspect(*,source: Path,root: Path,engine: Path,occurrence: str,study: str | None=None):
    need(sys.platform=='linux' and os.uname().machine=='x86_64', 'RECOVERY_PLATFORM', 'trusted Linux x86_64 only')
    need(root.is_absolute() and source.is_absolute() and engine.is_absolute(),
         'RECOVERY_PATH','exact absolute source, binary and root paths required')
    need(str(root)==os.path.realpath(root) and str(source)==os.path.realpath(source),
         'RECOVERY_PATH','root or source aliases are refused')
    need(bool(occurrence) and len(occurrence)<=128, 'RECOVERY_OCCURRENCE','bounded occurrence label required')
    for p in (root,root.parent): checked_dir(p) if p==root else need(p.is_dir(), 'RECOVERY_ROOT_PARENT','parent must exist')
    # Validate the complete root ancestry without following symlinks.
    ancestor=Path('/')
    for part in root.parts[1:]:
        ancestor=ancestor / part
        need(not ancestor.is_symlink(), 'RECOVERY_SYMLINK','root ancestry must be symlink-free')
    root_meta=checked_dir(root)
    need(engine.is_file() and not engine.is_symlink(),
         'RECOVERY_ENGINE', 'trusted installed native executable required')
    with ExitStack() as stack:
        # Advisory exclusive locks reject a concurrent original writer. Read-only
        # inspect never writes the reserved ROOT or OWNER files.
        def lock_original(path):
            fd=os.open(path,os.O_RDONLY|os.O_NOFOLLOW|os.O_CLOEXEC)
            stack.callback(os.close,fd)
            try:fcntl.flock(fd, fcntl.LOCK_EX|fcntl.LOCK_NB)
            except BlockingIOError as e:
                raise Refusal('RECOVERY_LIVE_OWNER',f'original reservation is locked: {path.name}') from e
            return fd
        root_lock=lock_original(root/'ROOT.json')
        root_rec,_,root_record_meta=read_record(root/'ROOT.json')
        rd=root_rec['descriptor']
        need(stamp(root_meta)==rd['root_identity'],
             'RECOVERY_ROOT_STAMP','root identity differs')
        need(stamp(root_record_meta)=={'device':str(os.fstat(root_lock).st_dev),'inode':str(os.fstat(root_lock).st_ino)},
             'RECOVERY_ROOT_STAMP','root reservation was replaced')
        need(rd['qualification_root']==str(root),'RECOVERY_ROOT_BINDING','root pathname differs from original reservation')
        relative=rd['source_store_request']
        need(isinstance(relative,str) and 0<len(relative)<=4096 and not relative.startswith('/'),
             'RECOVERY_STORE_PATH','invalid registered relative store')
        parts=relative.split('/')
        need(0<len(parts)<=32 and all(p not in ('','.','..','ROOT.json') for p in parts),
             'RECOVERY_STORE_PATH','unqualified path component')
        current=root
        for part in parts:
            current=current/part
            checked_dir(current)
        store=current
        expected={"ROOT.json", parts[0]}
        need({p.name for p in root.iterdir()}==expected,
             'RECOVERY_ROOT_INVENTORY','root inventory differs from original reservation')
        for i in range(1,len(parts)):
            parent=root.joinpath(*parts[:i])
            need({p.name for p in parent.iterdir()}=={parts[i]},
                 'RECOVERY_CONTAINER_INVENTORY','store container inventory differs')
        owner_lock=lock_original(store/'OWNER.json')
        schedule_path=store/'SCHEDULE.json'
        profile=read_record(schedule_path)[0]['descriptor'].get('profile') if schedule_path.exists() else None
        limit=MAX_REGRESSION_RECORDS if profile=='bounded-balanced-regression-serial-32-v1' else MAX_RECORDS
        records=read_inventory(store,limit)
        for name in ('OWNER.json','REGISTRATION.json','SCHEDULE.json','EVALUATION-PLAN.json'):
            need(name in records,'RECOVERY_CORE_MISSING',f'missing {name}')
        owner,_,owner_meta=records['OWNER.json']
        registration=records['REGISTRATION.json'][0]
        schedule=records['SCHEDULE.json'][0]
        eplan=records['EVALUATION-PLAN.json'][0]
        need(stamp(owner_meta)==stamp(os.fstat(owner_lock)),
             'RECOVERY_OWNER_STAMP','original owner record was replaced')
        prep=registration['descriptor']['preparation']
        prep_desc=prep['descriptor']
        need(rd['preparation_identity']==prep['identity']==owner['descriptor']['preparation_identity'],
             'RECOVERY_PREPARATION','original preparation identity differs')
        need(prep_desc['occurrence_label']==occurrence,
             'RECOVERY_OCCURRENCE','occurrence label differs')
        need(prep_desc['source_store_request']==relative,
             'RECOVERY_STORE_BINDING','source store differs')
        need(rd['source_execution_request']==prep_desc['execution_request'],
             'RECOVERY_EXECUTION_BINDING','execution identity differs')
        stored=registration['descriptor']['store']
        need(stored['source_store_request']==relative and stored['qualification_root']==str(root)
             and stored['resolved_store']==str(store) and stored['root_identity']==stamp(root_meta)
             and stored['store_identity']==stamp(checked_dir(store))
             and stored['root_reservation_file_identity']==stamp(root_record_meta),
             'RECOVERY_STORE_STAMP','source store original device/inode or path differs')
        need(registration['descriptor']['owner_identity']==owner['identity'],
             'RECOVERY_OWNER_BINDING','wrong original owner identity')
        need(stored['root_reservation_identity']==root_rec['identity'],
             'RECOVERY_ROOT_BINDING','root reservation hash differs')
        for row in stored['container_chain']:
            idx=row['ordinal']
            p=root if idx==0 else root.joinpath(*parts[:idx])
            need(stamp(checked_dir(p))==row['identity'],
                 'RECOVERY_CONTAINER_STAMP','original store ancestor changed')
        # Verify source with the pinned native checker, without creating a
        # writer or importing a serialized checked descriptor as authority.
        cmd=[str(engine),'plan',str(source)]
        if study is not None:cmd+=['--study',study]
        try:p=subprocess.run(cmd,capture_output=True,text=True,check=False,timeout=15)
        except (OSError,subprocess.TimeoutExpired) as e:
            raise Refusal('RECOVERY_NATIVE_CHECKER',str(e)) from e
        need(p.returncode==0,'RECOVERY_SOURCE_PLAN',f'native checking refused source: {p.stderr[:300]}')
        version=subprocess.run([str(engine),'--version'],capture_output=True,text=True,check=False,timeout=5)
        need(version.returncode==0
             and prep_desc['engine_version'] in version.stdout
             and prep_desc['engine_build'] in version.stdout,
             'RECOVERY_ENGINE_VERSION','original engine and build binding mismatch')
        checked_json=p.stdout.rstrip('\n')
        checked=json.loads(checked_json)
        compact=prep_desc['profile']=='balanced-regression-compact-registration-v1'
        expanded=schedule['descriptor']['profile']=='bounded-balanced-regression-serial-32-v1'
        if compact:
            scenarios=checked['scientific']['descriptor']['scenarios']
            cases=set()
            inference_subset=1<=len(scenarios)<=8 and 1<=checked['counts']['replicates']<=4
            for scenario in scenarios:
                g=scenario['generator']
                case=(g.get('count'),g.get('row_model'),g.get('row_slope'))
                inference_subset=inference_subset and (g.get('law')=='IndependentRows'
                    and case[0] in (20,40) and case[1] in ('1/1','2/1') and case[2] in ('0/1','1/2')
                    and g.get('row_intercept')=='1/2' and case not in cases
                    and any(p['role']=='TestDecision' and 'inference_contract' in p
                            for m in scenario['methods'] for p in m['ports']))
                cases.add(case)
            need(((expanded and prep_desc['unit_count']==32)
                  or (inference_subset and schedule['descriptor']['profile']=='bounded-complete-serial-producers-v1'
                      and prep_desc['unit_count']==checked['counts']['units']<=16))
                 and hashlib.sha256(checked_json.encode()).hexdigest()==prep_desc['checked_document_sha256'],
                 'RECOVERY_SOURCE_BINDING','compact source or resource profile differs from original')
        else:
            need(checked_json==prep_desc['checked_document_json'],'RECOVERY_SOURCE_BINDING',
                 'source, path, study, reference/build or checked plan differs from original')
        ids=checked['identities']
        for key,prepkey in [('source','source'),('scientific','scientific_plan'),
                            ('execution_request','execution_request'),('report_request','report_request'),
                            ('binding','source_inspection_binding')]:
            need(ids[key]['sha256']==prep_desc[prepkey],
                 'RECOVERY_IDENTITY_BINDING',f'{key} does not match original registration')
        need(checked['execution_request']['request']['store']==relative,
             'RECOVERY_STORE_BINDING','source execute declaration does not match original')
        need(eplan['descriptor']['plan']['descriptor']['source_identity']==ids['source']['sha256'],
             'RECOVERY_EVALUATION_BINDING','evaluation plan has wrong source')
        need(schedule['descriptor']['preparation_identity']==prep['identity']
             and schedule['descriptor']['registration_identity']==registration['identity']
             and schedule['descriptor']['predecessor']==registration['identity'],
             'RECOVERY_SCHEDULE_BINDING','schedule does not descend from registration')
        # Every retained event must be a contiguous durable source-bound chain.
        events={}; payloads={}
        for name,(item,raw,meta) in records.items():
            d=item['descriptor']
            if name in ('OWNER.json','REGISTRATION.json','SCHEDULE.json','EVALUATION-PLAN.json'):
                continue
            if re.fullmatch(r'.*-CANDIDATE.json',name):
                payloads[name]=item
                continue
            ordinal=d.get('event_ordinal')
            need(isinstance(ordinal,int) and ordinal>0 and ordinal not in events,
                 'RECOVERY_EVENT_ORDINAL',f'bad/duplicate ordinal in {name}')
            events[ordinal]=(name,item)
        need(set(events)==set(range(1,len(events)+1)),
             'RECOVERY_EVENT_GAP','durable event ordinals are not a contiguous prefix')
        previous=schedule['identity']
        for ordinal in sorted(events):
            name,item=events[ordinal];d=item['descriptor']
            predecessor=d.get('predecessor')
            if predecessor is None and re.fullmatch(r'UNIT-\d{6}-BEGIN.json',name):
                predecessor=d['serial_context']['predecessor']
            need(predecessor==previous,'RECOVERY_EVENT_CHAIN',f'predecessor mismatch at {name}')
            if re.fullmatch(r'UNIT-\d{6}-COMMIT.json',name):
                event=d['event']
                need(event['descriptor']['event_ordinal']==ordinal
                     and event['descriptor']['predecessor']==previous
                     and identity('simlang/commitment/event/v1',event['descriptor'])==event['identity'],
                     'RECOVERY_GENERATOR_EVENT','generator commitment event invalid')
                previous=event['identity']
            else:previous=item['identity']
        # Corroborate producer- and evaluation-side payloads against their
        # exact envelopes. A candidate without an acknowledged commit is only
        # an unresolved original attempt: this inspector never re-dispatches.
        for name,item in payloads.items():
            base=name.removesuffix('CANDIDATE.json')
            begin=base+'BEGIN.json';commit=base+'COMMIT.json'
            need(begin in records, 'RECOVERY_CANDIDATE_ORPHAN',f'candidate without begin: {name}')
            if commit in records:
                d=records[commit][0]['descriptor'];candidate_id=item['identity']
                if 'candidate_identity' in d:
                    need(d['candidate_identity']==candidate_id,
                         'RECOVERY_CANDIDATE_LINK',f'wrong candidate referenced by {commit}')
                elif 'payload' in d:
                    pl=d['payload']; raw=records[name][1]
                    need(pl.get('candidate_identity',pl.get('identity'))==candidate_id
                         and pl.get('file')==name and pl['sha256']==hashlib.sha256(raw).hexdigest()
                         and pl['bytes']==len(raw),
                         'RECOVERY_CANDIDATE_LINK',f'payload bytes or identity disagree: {commit}')
        for name,(item,_,_) in records.items():
            if re.fullmatch(r'(?:UNIT-\d{6}(?:-CONSUMER-\d{6})?|EVALUATION-\d{6})-COMMIT.json',name):
                base=name.removesuffix('COMMIT.json')
                need(base+'BEGIN.json' in records and base+'CANDIDATE.json' in payloads,
                     'RECOVERY_COMMIT_DEPENDENCY',f'commit without original BEGIN/candidate: {name}')
        # The source-selected snapshot is independently checked against each
        # original contribution commitment. It is never imported for dispatch.
        for name,(record,_,_) in records.items():
            if not re.fullmatch(r'SNAPSHOT-\d{6}.json',name):
                continue
            sd=record['descriptor']
            need(sd['source_identity']==ids['source']['sha256']
                 and sd['binding_identity']==ids['binding']['sha256'],
                 'RECOVERY_SNAPSHOT_BINDING','snapshot source identity differs')
            inference_report=all('inference_reports' in scenario
                                 for scenario in checked['scientific']['descriptor']['scenarios'])
            for item in sd['selection']:
                idx=item['task_identity']
                matched=[(n,v[0]) for n,v in records.items()
                         if re.fullmatch(r'EVALUATION-\d{6}-COMMIT.json',n)
                         and v[0]['descriptor']['task_identity']==idx]
                need(len(matched)==1,'RECOVERY_SELECTION_LINK',
                     'snapshot selection lacks exact committed task')
                filename,commit=matched[0]
                cd=commit['descriptor']
                need(item['commit_identity']==commit['identity']
                     and item['candidate_identity']==cd['candidate_identity']
                     and item['evaluation_revision']==cd['evaluation_revision']
                     and item['contribution_key']==cd['contribution_key']
                     and item['contribution']==cd['result'],
                     'RECOVERY_SELECTION_LINK',f'selection disagrees with {filename}')
                if inference_report:
                    candidate=payloads[filename.replace('-COMMIT.json','-CANDIDATE.json')]
                    selection=candidate['descriptor']['selection']
                    need('selection' not in item
                         and item['selection_identity']==identity('simlang/evaluation/selection/v1', selection),
                         'RECOVERY_SELECTION_LINK','compact selection differs from original evaluated operands')
            if expanded or inference_report:
                links=sd['unit_closure_references_v1']
                need('unit_closures' not in sd and len(links)==sd['scientific_units_completed'],
                     'RECOVERY_CLOSURE_LINK','invalid compact snapshot closure membership')
                for u,link in enumerate(links,1):
                    fn=f'UNIT-{u:06}-EVALUATION-CLOSURE.json'
                    need(fn in records and link=={
                        'unit_index':u,'identity':records[fn][0]['identity'],'sha256':hashlib.sha256(records[fn][1]).hexdigest()
                    },'RECOVERY_CLOSURE_LINK','snapshot closure differs from original')
            else:
                for unitclosure in sd['unit_closures']:
                    u=unitclosure['descriptor']['unit_index']
                    fn=f'UNIT-{u:06}-EVALUATION-CLOSURE.json'
                    need(fn in records and records[fn][0]==unitclosure,
                         'RECOVERY_CLOSURE_LINK','snapshot closure differs from original')
        units=schedule['descriptor']['unit_count']
        roster=schedule['descriptor']['executable_task_count']
        eval_roster=eplan['descriptor']['plan']['descriptor']['evaluation_task_count']
        gens=count_pattern(records,r'UNIT-\d{6}-COMMIT.json')
        consumers=count_pattern(records,r'UNIT-\d{6}-CONSUMER-\d{6}-COMMIT.json')
        reconciled=count_pattern(records,r'UNIT-\d{6}-RECONCILIATION.json')
        evals=count_pattern(records,r'EVALUATION-\d{6}-COMMIT.json')
        closed=count_pattern(records,r'UNIT-\d{6}-EVALUATION-CLOSURE.json')
        need(gens<=units and consumers+gens<=roster and reconciled<=units
             and evals<=eval_roster and closed<=units,
             'RECOVERY_ROSTER_COUNT','committed tasks exceed original roster')
        for idx in range(1,gens+1):
            need(f'UNIT-{idx:06}-COMMIT.json' in records,
                 'RECOVERY_GENERATOR_GAP','generator commits not an original prefix')
        for idx in range(1,evals+1):
            need(f'EVALUATION-{idx:06}-COMMIT.json' in records,
                 'RECOVERY_EVALUATION_GAP','evaluation commits not an original prefix')
        for idx in range(1,closed+1):
            need(f'UNIT-{idx:06}-EVALUATION-CLOSURE.json' in records,
                 'RECOVERY_UNIT_GAP','unit closures not a prefix')
        report_names=sorted(n for n in records if re.fullmatch(r'REPORT-\d{6}.json',n))
        snapshot_names=sorted(n for n in records if re.fullmatch(r'SNAPSHOT-\d{6}.json',n))
        need(len(report_names)<=16 and len(snapshot_names)<=16,'RECOVERY_REPORT_COUNT','too many reports or snapshots')
        cells=0;sha_reports=[]
        for i,name in enumerate(report_names,1):
            need(name==f'REPORT-{i:06}.json','RECOVERY_REPORT_ORDER','report version not consecutive')
            report,raw,_=records[name]
            ref=report['descriptor']['snapshot_identity']
            snaps=[(n,v[0]) for n,v in records.items() if re.fullmatch(r'SNAPSHOT-\d{6}.json',n) and v[0]['identity']==ref]
            need(len(snaps)==1,'RECOVERY_REPORT_SNAPSHOT','original snapshot not found')
            sd=snaps[0][1]['descriptor']
            need(report['descriptor']['source_identity']==ids['source']['sha256']
                 and report['descriptor']['binding_identity']==ids['binding']['sha256']
                 and sd['source_identity']==ids['source']['sha256']
                 and sd['binding_identity']==ids['binding']['sha256'],
                 'RECOVERY_REPORT_BINDING','original report source/binding mismatch')
            # Reconstructed projection is compared with the immutable snapshot,
            # not with private observations, and performs no scientific work.
            cells+=verify_report(report, snaps[0][1], checked['report_request'], ids['report_request']['sha256'])
            sha_reports.append(hashlib.sha256(raw).hexdigest())
        unresolved=[n for n in records if re.fullmatch(r'(?:UNIT-\d{6}(?:-CONSUMER-\d{6})?|EVALUATION-\d{6})-BEGIN.json',n)
                    and n.replace('-BEGIN.json','-COMMIT.json') not in records]
        pending_cands=[n for n in payloads if n.replace('-CANDIDATE.json','-COMMIT.json') not in records]
        finished=(gens==units and consumers+gens==roster and reconciled==units and evals==eval_roster
                  and closed==units and bool(report_names) and bool(snapshot_names) and not unresolved)
        state='CompleteReportVerified' if finished else 'InterruptedAttemptInspectionOnly' if unresolved else 'IncompleteOriginalRosterInspectionOnly'
        # Distinguish data verified from authority: this check NEVER opens
        # a writable owner, never draws RNG, and never imports its JSON.
        result={
            'schema':'SimLang-ReadOnlyRecoveryAssessment-v1', 'status':'Verified',
            'state':state, 'source_identity':ids['source']['sha256'],
            'original_binding_identity':ids['binding']['sha256'],
            'original_occurrence_label':occurrence,
            'original_registration_identity':registration['identity'],
            'last_verified_event_ordinal':len(events), 'last_verified_event_tip':previous,
            'original_unit_count':units, 'original_executable_task_count':roster,
            'original_evaluation_task_count':eval_roster,
            'committed_generators':gens,'committed_consumers':consumers,
            'producer_units_reconciled':reconciled,
            'committed_evaluations':evals,'scientific_units_closed':closed,
            'snapshot_versions_verified':len(snapshot_names),
            'report_versions_verified':len(report_names),
            'requested_aggregate_cells_projected':cells,
            'original_report_byte_sha256':sha_reports,
            'unresolved_begin_count':len(unresolved),
            'uncommitted_candidate_count':len(pending_cands),
            'store_records_verified':len(records),'source_binding_verified':True,
            'original_store_stamps_verified':True,'durable_event_chain_verified':True,
            'report_projection_verified':True if report_names else False,
            'reader_did_not_write':True,'primitive_words_consumed_by_recovery':0,
            'scientific_dispatch_by_recovery':0,'recovered_task_invocations':0,
            'recovered_writer_authorized':False,'resume_authorized':False,
            'public_run_file_authorized':False,
        }
        return result

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--source',type=Path,required=True)
    p.add_argument('--root',type=Path,required=True)
    p.add_argument('--engine',type=Path,required=True)
    p.add_argument('--occurrence',required=True)
    p.add_argument('--study')
    args=p.parse_args()
    try:
        result=inspect(source=args.source,root=args.root,engine=args.engine,
                       occurrence=args.occurrence,study=args.study)
    except (Refusal,OSError,KeyError,TypeError,IndexError) as e:
        print(json.dumps({'schema':'SimLang-ReadOnlyRecoveryDiagnostic-v1',
                          'status':'Refused','code':e.code if isinstance(e,Refusal) else 'RECOVERY_RECORD_STRUCTURE',
                          'message':str(e),'resume_authorized':False,'scientific_work_started':False},
                         separators=(',',':')),file=sys.stderr)
        return 4
    print(json.dumps(result,separators=(',',':')))
    return 0

if __name__=='__main__':sys.exit(main())
