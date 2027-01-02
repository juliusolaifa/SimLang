"""Verify a published original store without opening a writer or altering its records."""
import argparse
import importlib
import json
from pathlib import Path
import re
import stat
import time
import zipfile

import host_preflight as host
from run_original import HERE, LABELS, require, verify_reference, write_json


def unpack(artifact,payload):
    with zipfile.ZipFile(artifact) as zip_file:
        members=zip_file.infolist()
        names={item.filename for item in members}
        require(len(names)==len(members),'duplicate publication archive member')
        for entry in members:
            path=Path(entry.filename)
            require(not path.is_absolute() and '..' not in path.parts
                    and not stat.S_ISLNK(entry.external_attr >> 16),'unsafe archive pathname or type')
        zip_file.extractall(payload)
    sums=payload/'EVIDENCE.sha256'
    expected={}
    for line in sums.read_text().splitlines():
        digest,path=line.split('  ',1)
        item=Path(path)
        require(not item.is_absolute() and '..' not in item.parts and item not in expected,'invalid original evidence manifest path')
        expected[item]=digest
    found={p.relative_to(payload) for p in payload.rglob('*') if p.is_file() and p!=sums}
    require(set(expected)==found,'original archive retained inventory differs from its manifest')
    for item,digest in expected.items():
        require(host.sha256(payload/item)==digest,f'published original object changed: {item}')
    return len(expected)


def portable_custody(q,root,store,plan,report_path,settings):
    inspector=q.INSPECT
    ids=plan['identities']
    read=lambda path:json.loads(path.read_bytes())
    root_reservation=read(root/'ROOT.json')
    root_d=root_reservation['descriptor']
    q.require(root_reservation['identity']==inspector['identity']('simlang/occurrence/root-owner/v1',root_d),
              'original root reservation identity differs')
    registration=read(store/'REGISTRATION.json')
    reg=registration['descriptor']
    owner=read(store/'OWNER.json')
    schedule=read(store/'SCHEDULE.json')
    prep=reg['preparation']
    q.require(root_d['preparation_identity']==prep['identity']==owner['descriptor']['preparation_identity']
              and reg['store']['root_reservation_identity']==root_reservation['identity']
              and reg['store']['root_identity']==root_d['root_identity']
              and reg['store']['qualification_root']==root_d['qualification_root']
              and reg['owner_identity']==owner['identity'] and schedule['descriptor']['registration_identity']==registration['identity'],
              'authenticated archived root/store/owner lineage differs')
    for name,field in [('source','source'),('scientific','scientific_plan'),('execution_request','execution_request'),
                       ('report_request','report_request'),('binding','source_inspection_binding')]:
        q.require(prep['descriptor'][field]==ids[name]['sha256'],'archived original registration identity differs')
    records={p.name:(read(p),p) for p in store.glob('*.json')}
    counts=settings['scientific_counters']
    commits={d['descriptor']['task_identity']:d for name,(d,_) in records.items()
             if re.fullmatch(r'EVALUATION-\d{6}-COMMIT.json',name)}
    for suffix,count in (('COMMIT',counts['units']),('RECONCILIATION',counts['units']),('EVALUATION-CLOSURE',counts['units'])):
        q.require({name for name in records if re.fullmatch(rf'UNIT-\d{{6}}-{suffix}.json',name)}
                  == {f'UNIT-{i:06}-{suffix}.json' for i in range(1,count+1)}, 'original complete scientific unit prefix differs')
    q.require(len(commits)==counts['contributions'],'wrong scientific evaluation count')
    for path in records:
        if path.endswith('-BEGIN.json') or path.endswith('-CANDIDATE.json'):
            replacement=re.sub(r'-(?:BEGIN|CANDIDATE)\.json$','-COMMIT.json',path)
            q.require(replacement in records,'original attempt unresolved in archived evidence')
    report=read(report_path)
    snapshots=[d for name,(d,_) in records.items() if re.fullmatch(r'SNAPSHOT-\d{6}.json',name)]
    q.require(len(snapshots)==1,'wrong original snapshot population')
    snap=snapshots[0]; descriptor=snap['descriptor']
    q.require(report['descriptor']['snapshot_identity']==snap['identity']
              and descriptor['source_identity']==report['descriptor']['source_identity']==ids['source']['sha256']
              and descriptor['binding_identity']==report['descriptor']['binding_identity']==ids['binding']['sha256'],
              'report/snapshot source lineage differs')
    for item in descriptor['selection']:
        commit=commits[item['task_identity']]; d=commit['descriptor']
        q.require(item['commit_identity']==commit['identity'] and item['candidate_identity']==d['candidate_identity']
                  and item['evaluation_revision']==d['evaluation_revision'] and item['contribution_key']==d['contribution_key']
                  and item['contribution']==d['result'],'snapshot selected different original contribution')
    q.require(len(descriptor['selection'])==len(commits),'snapshot lost original contribution evidence')
    if 'unit_closure_references_v1' in descriptor:
        closures=[]
        for i in range(1,counts['units']+1):
            closure,path=records[f'UNIT-{i:06}-EVALUATION-CLOSURE.json']
            closures.append({'unit_index':i,'identity':closure['identity'],'sha256':host.sha256(path)})
        q.require(closures==descriptor['unit_closure_references_v1'],'snapshot closure identities differ')
    else:
        q.require(descriptor['unit_closures']==[records[f'UNIT-{i:06}-EVALUATION-CLOSURE.json'][0]
                  for i in range(1,counts['units']+1)],'snapshot closure evidence differs')
    cells=inspector['verify_report'](report,snap,plan['report_request'],ids['report_request']['sha256'])
    q.require(cells==counts['report_cells'],'independent archived report projection differs')
    return {'root_identity':root_reservation['identity'],'registration_identity':registration['identity'],
            'snapshot_identity':snap['identity'],'native_report_identity':report['identity'],
            'report_sha256':host.sha256(report_path),'scientific_replays':0,'unresolved_attempts':0}


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--study',choices=LABELS,required=True)
    parser.add_argument('--artifact',type=Path,required=True)
    parser.add_argument('--sha256',required=True)
    parser.add_argument('--output',type=Path,required=True)
    opts=parser.parse_args()
    out=opts.output.resolve()
    out.mkdir(parents=True,exist_ok=True)
    require(host.sha256(opts.artifact)==opts.sha256,'original GitHub artifact digest differs')
    registration=json.loads((HERE/'WORKLOAD_RUNNER_REGISTRATION.json').read_text())
    settings=registration['studies'][opts.study]
    verify_reference(opts.study,settings)
    verifier=importlib.import_module('verify_'+opts.study.lower())
    start=time.monotonic()
    payload=out/'original-artifact'
    count=unpack(opts.artifact,payload)
    root=payload/'new-store'
    store=root/LABELS[opts.study][1]
    plan_file=payload/'native-plan.json'
    require(host.sha256(plan_file)==settings['nondispatch_plan_sha256'],'archived execution source plan bytes differ')
    plan=json.loads(plan_file.read_bytes())
    reports=list(store.glob('REPORT-*.json'))
    require(len(reports)==1,'expected one completed original report')
    report=reports[0]
    require((payload/'native-recovery.exit').read_text().strip()=='0'
            and report.read_bytes()+b'\n'==(payload/'native-recovery.stdout').read_bytes(),
            'native original execution did not publish the retained immutable report')
    require((payload/'producer.stdout').read_bytes()==b'DURABLE producer\n'
            and json.loads((payload/'producer-measurement.json').read_bytes())['signal']=='SIGKILL',
            'native original run lacks recorded durable process loss')
    prefix=json.loads((payload/'pre-recovery-prefix.json').read_bytes())
    require(prefix and all(host.sha256(root/path)==stamp[1] for path,stamp in prefix.items()),
            'archived scientific prefix bytes differ')
    desc=json.loads(report.read_bytes(),object_pairs_hook=verifier.unique_fields)['descriptor']
    accounting=verifier.verify(store,plan,desc,out)
    custody=portable_custody(verifier.q,root,store,plan,report,settings)
    accounting['independent_assertions']=verifier.q.CHECKS
    (out/'verified-native-report.json').write_bytes(report.read_bytes())
    write_json(out/'portable-custody.json',custody|{'original_archive_sha256':opts.sha256,
               'archived_files_verified':count,'original_prefix_files_verified':len(prefix),
               'original_filesystem_stamps': 'Recorded by the original run. Archive checkout has a separate device and inode identity.',
               'restored_writable_store':False})
    write_json(out/'original-accounting.json',accounting|custody|{'status':'PASS','zero_new_scientific_work':True,
               'wall_seconds':time.monotonic()-start})
    print(f"S3D4E {opts.study} retained PASS {accounting['independent_assertions']} independent assertions; "
          f"{accounting['units']} original units and {accounting['report_cells']} report cells. Zero new science.")


if __name__=='__main__':
    main()
