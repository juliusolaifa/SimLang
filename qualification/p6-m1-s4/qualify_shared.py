"""Verify a two-unit native shared-operation study through the public report."""
import argparse
from collections import defaultdict
from copy import deepcopy
import hashlib
import importlib.util
import json
import math
from pathlib import Path
import select
import signal
import statistics
import stat
import subprocess
import sys
import zipfile

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location('ordered_reference', HERE.parent/'p6-m1-s3a/qualify.py')
rows = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(rows)
q = rows.q
SOURCE = HERE/'SharedStatistics.sl'
STORE = 'results/shared-statistics'
LABEL = 's4b1-shared-statistics'


def equal(actual, expected, description):
    q.require(math.isclose(actual, expected, rel_tol=3e-14, abs_tol=3e-14), description)


def verify_rng(unit, candidate, start, slot):
    packet = candidate['primitive_packet']['descriptor']
    q.require(packet['start'] == start and packet['slot'] == slot and packet['seed'] == 20261230,
              'exact stream start and identity')
    state = start
    numerators = []
    for _ in range(8):
        a,b,c,d,e,f = state
        x = (1403580*b - 810728*a) % rows.MODULI[0]
        y = (527612*f - 1370589*d) % rows.MODULI[1]
        numerators.append((x-y) % rows.MODULI[0] or rows.MODULI[0])
        state = [b,c,x,e,f,y]
    q.require(packet['numerators'] == numerators and packet['end'] == state and packet['steps'] == 8
              and candidate['primitive_words_consumed'] == 8 and packet['complete'], 'exact finite RNG obligations')
    q.require(unit['generator_task'] == candidate['task_identity'], 'one source-bound generator per unit')
    expected = [1.0 + 2.0 * z for z in rows.packet_values(numerators, [0.0]*4, 1)]
    observed = [q.bits(word) for word in candidate['outputs'][0]['descriptor']['value_bits']]
    q.require(rows.compare(observed, expected, 1), 'independent Box–Muller sample from exact stream words')
    return observed


def verify_release(store, stdout, plan):
    published, = store.glob('REPORT-*.json')
    q.require(published.read_bytes() + b'\n' == stdout, 'native public report is the immutable stored report')
    native_report = rows.envelope(published)
    report = native_report['descriptor']
    path, = store.glob('SNAPSHOT-*.json')
    snapshot = rows.envelope(path)
    snapshot_desc = snapshot['descriptor']
    verify_projection = q.INSPECT['verify_report']
    report_request = plan['identities']['report_request']['sha256']
    q.require(verify_projection(native_report,snapshot,plan['report_request'],report_request)==3,
              'public report is the exact projection of the source-bound sealed snapshot')
    mutated = deepcopy(native_report)
    mutated['descriptor']['tables'][0]['rows'][0]['cells'][0]['denominator'] = 1
    try:
        verify_projection(mutated,snapshot,plan['report_request'],report_request)
    except q.INSPECT['Refusal'] as error:
        q.require(error.code == 'RECOVERY_REPORT_PROJECTION', 'wrong scientific denominator refused')
    else:
        raise AssertionError('corrupted report projection accepted')
    q.require(report['source_identity'] == snapshot_desc['source_identity'] == plan['identities']['source']['sha256']
              and report['binding_identity'] == snapshot_desc['binding_identity'] == plan['identities']['binding']['sha256'],
              'original report, snapshot and plan preserve source and build binding')
    schedule = rows.read(store/'SCHEDULE.json')
    q.require(report['scientific_units_completed'] == 2 and report['evaluation_tasks_completed'] == 6,
              'both scientific units and all six contributions closed')
    q.require(len(list(store.glob('UNIT-*-CANDIDATE.json'))) > 2, 'real governed consumers ran')
    outputs = defaultdict(list)
    commits_by_task = {}
    for slot, (unit, start) in enumerate(zip(schedule['units'], rows.starts(20261230, 2), strict=True)):
        prefix = unit['record_prefix']
        generator = rows.read(store/(prefix+'CANDIDATE.json'))
        gen_commit = rows.envelope(store/(prefix+'COMMIT.json'))
        q.require(gen_commit['descriptor']['attempt']['attempt'] == 1, 'exactly one generator attempt')
        observed = verify_rng(unit, generator, start, slot)
        mean = statistics.mean(observed)
        sd = statistics.stdev(observed)
        consumer = {}
        for file in sorted(store.glob(prefix+'CONSUMER-*-CANDIDATE.json')):
            item = rows.envelope(file)
            record = item['descriptor']
            commit = rows.envelope(file.with_name(file.name.replace('-CANDIDATE','-COMMIT')))
            accepted = commit['descriptor']
            q.require(record['primitive_words_consumed'] == 0
                      and record['parent_generator_commit'] == gen_commit['identity']
                      and accepted['attempt'] == 1 and accepted['payload']['identity'] == item['identity']
                      and accepted['payload']['sha256'] == q.sha(file.read_bytes()),
                      'consumer must bind exact generator and its one authenticated invocation')
            task = record['task']
            owner = task['method_owner']
            owner = owner.rsplit(':',1)[-1] if owner else None
            key = (owner,task['kind'],task['name'])
            q.require(key not in consumer, 'one original task per bound port')
            witnesses = {p['descriptor']['edge']['name']:p['descriptor'] for p in record['inputs']}
            if '@target_identity' in witnesses:
                target = witnesses['@target_identity']
                q.require(target['value'] is None and not target['provenance']['numerical_truth_access'],
                          'a method cannot consume descriptive target truth')
            consumer[key] = (commit['identity'], record['result'], witnesses)
            commits_by_task[record['task_identity']] = (unit['unit_index'], key, commit['identity'])
        q.require(len(consumer) == 11, 'exact unit task roster without per-consumer recomputation')
        obs_id, result, _ = consumer[(None,'observation','X')]
        q.require([q.bits(word) for word in result['value']['value_bits']] == observed,
                  'one exact shared observation projection')
        center_id, center, center_inputs = consumer[(None,'shared_operation','center')]
        spread_id, spread, spread_inputs = consumer[(None,'shared_operation','spread')]
        failed_id, failed, fail_inputs = consumer[(None,'shared_operation','failed')]
        for name, result, inputs, expect in [('center',center,center_inputs,mean),('spread',spread,spread_inputs,sd)]:
            exact_observed = inputs['X']
            q.require(exact_observed['provenance']['identity'] == obs_id
                      and exact_observed['edge']['required_grant'] == 'observed', 'shared observation permission differs')
            equal(q.bits(result['value']['bits']), expect, f'independent {name}')
        q.require(fail_inputs['center']['provenance']['identity'] == center_id
                  and (failed['status'],failed['code'],failed['value']) == ('NumericalUnavailable','ZERO_DIVISOR',None),
                  'registered zero division depends on exactly one committed center port')
        for owner, name, producer in [('Center','center',center_id),('Contrast','center',center_id),
                                      ('Contrast','spread',spread_id),('Contrast','unavailable',failed_id)]:
            _, _, witnesses = consumer[(owner,'input',name)]
            edge = witnesses[name]
            q.require(edge['provenance']['identity'] == producer and edge['edge']['required_grant']=='internal',
                      'exact shared port and grant binding')
        for owner,name,estimated in [('Center','estimate',mean),('Contrast','estimate',mean+sd),('Contrast','affected',None)]:
            _, result, witnesses = consumer[(owner,'output',name)]
            if estimated is None:
                q.require(result == failed and witnesses['unavailable']['provenance']['identity'] == consumer[(owner,'input','unavailable')][0],
                          'only its dependent output inherits the unavailable result')
            else:
                equal(q.bits(result['value']['bits']),estimated,'independent fitted scientific output')
                outputs[owner].append(estimated-1.0)
        closure = rows.read(store/(prefix+'EVALUATION-CLOSURE.json'))
        q.require(closure['status'] == 'CompletedWithUnavailable', 'cohort preserves completed failure')
    paths = sorted(store.glob('EVALUATION-*-COMMIT.json'))
    contributions = {}
    original_commits = {}
    for path in paths:
        receipt = rows.envelope(path)
        committed = receipt['descriptor']
        candidate = rows.envelope(path.with_name(path.name.replace('-COMMIT','-CANDIDATE')))
        q.require(committed['candidate_identity'] == candidate['identity']
                  and committed['result'] == candidate['descriptor']['result'], 'exact committed contribution evidence')
        contributions[committed['task_identity']] = candidate['descriptor']
        original_commits[committed['task_identity']] = receipt
    q.require(len(contributions)==6 and len(snapshot_desc['selection'])==6, 'exact contribution count')
    for selection in snapshot_desc['selection']:
        receipt = original_commits[selection['task_identity']]
        committed = receipt['descriptor']
        q.require(selection['commit_identity']==receipt['identity']
                  and selection['candidate_identity']==committed['candidate_identity']
                  and selection['contribution']==committed['result'], 'sealed selection preserves exact contribution custody')
    for unit,closure in enumerate(snapshot_desc['unit_closures'],1):
        q.require(rows.envelope(store/f'UNIT-{unit:06}-EVALUATION-CLOSURE.json')==closure,
                  'sealed snapshot preserves its exact two original unit closure records')
    row, = report['tables'][0]['rows']
    received = {c['evaluation_name']:c for c in row['cells']}
    selections = {c['evaluation_name']:c for c in snapshot_desc['cells']}
    q.require(set(received) == set(selections) == {'CenterBias','ContrastBias','AffectedBias'},
              'exact report and sealed snapshot cell roster')
    for name, owner, role in [('CenterBias','Center','estimate'),('ContrastBias','Contrast','estimate'),('AffectedBias','Contrast','affected')]:
        cell = received[name]
        members = selections[name]['unit_dispositions']
        q.require([ref['unit_index'] for ref in members] == [1,2], 'report cohort order')
        for ref in members:
            contribution = contributions[ref['task_identity']]
            selected = contribution['selection']
            task = selected['operand_task']
            index, key, commitment = commits_by_task[task['task']['identity']]
            q.require(index == ref['unit_index'] and key == (owner,'output',role)
                      and commitment == selected['operand_commit_identity']
                      and ref['outcome'] == contribution['result']
                      and selected['reference_target']['identity'] == task['declaration']['target'],
                      'scientific report custody preserved')
        if role == 'affected':
            q.require(cell['status']=='Withheld' and cell['denominator'] is None and cell['value'] is None
                      and cell['reason']=='UnavailableMandatoryContribution', 'unavailable outcome has no numerical claim')
        else:
            q.require(cell['status']=='Available' and cell['denominator']==2, 'available sibling complete cohort')
            equal(q.bits(cell['value']['bits']),statistics.mean(outputs[owner]),'independent report aggregation')
    event_count, tip = rows.verify_chain(store)
    return {'scientific_units':2,'rng_words':16,'observations':8,'shared_port_attempts':6,'contributions':6,
            'scientific_replays':0,'report_cells':3,'report_sha256':q.sha(published.read_bytes()), 'events':event_count,'tip':tip}


def verify_retained(artifact, digest, out):
    out.mkdir(exist_ok=True)
    with artifact.open('rb') as incoming:
        q.require(hashlib.file_digest(incoming,'sha256').hexdigest()==digest, 'exact original Actions archive')
    original=out/'original'
    with zipfile.ZipFile(artifact) as archive:
        names=set()
        for item in archive.infolist():
            path=Path(item.filename)
            q.require(not path.is_absolute() and '..' not in path.parts and path not in names
                      and not stat.S_ISLNK(item.external_attr>>16), 'bounded unique portable artifact path')
            names.add(path)
        archive.extractall(original)
    expected={}
    manifest=original/'EVIDENCE.sha256'
    for line in manifest.read_text().splitlines():
        checksum,member=line.split('  ',1)
        path=Path(member)
        q.require(not path.is_absolute() and '..' not in path.parts and path not in expected, 'valid evidence manifest member')
        expected[path]=checksum
    files={p.relative_to(original) for p in original.rglob('*') if p.is_file() and p != manifest}
    q.require(set(expected)==files, 'complete archived scientific evidence manifest')
    for path,checksum in expected.items():
        q.require(q.sha((original/path).read_bytes())==checksum, f'original file custody: {path}')
    original=original/'shared'
    q.require((original/'killed-producer.stdout').read_bytes()==b'DURABLE producer\n'
              and (original/'same-store-recovery.exit').read_text().strip()=='0',
              'verified original durable cut and successful native public recovery')
    for label,code in [('wrong-producer','SOURCE_PROFILE'),('wrong-port','SHARED_OPERATION_PORT'),
                       ('private-truth','UNBOUND_NAME'),('source-cycle','UNBOUND_NAME'),('duplicate-draw','GENERATOR_PROFILE'),
                       ('wrong-role','SE_ASSOCIATION'),('wrong-target','TARGET_BINDING'),('wrong-type','INPUT_SHAPE')]:
        q.require(json.loads((original/(label+'.stderr')).read_bytes())['code']==code
                  and not (original/(label+'.stdout')).read_bytes(), 'exact original refusal: '+label)
    root=original/'occurrence'
    prefix=json.loads((original/'retained-prefix.json').read_bytes())
    q.require(bool(prefix) and all(q.sha((root/path).read_bytes())==stamp[1] for path,stamp in prefix.items()),
              'all originally preserved prefix file bytes agree')
    report=(original/'same-store-recovery.stdout').read_bytes()
    plan=json.loads((original/'declared-plan.stdout').read_bytes())
    accounting=verify_release(root/STORE,report,plan)
    (out/'verified-native-report.json').write_bytes(report)
    (out/'accounting.json').write_text(json.dumps(accounting|{'independent_assertions':q.CHECKS,'prefix_records':len(prefix),
       'archived_evidence_files':len(files),'zero_new_scientific_work':True,'status':'PASS'},indent=2)+'\n')
    print(f"S4B1 retained PASS: {q.CHECKS} independent assertions; all original shared tasks and three report cells; zero new science")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--artifact',type=Path)
    parser.add_argument('--artifact-sha256')
    parser.add_argument('--evidence',type=Path,required=True)
    for field in ('binary','driver'):
        parser.add_argument('--'+field, type=Path)
    args = parser.parse_args()
    if args.artifact:
        if not args.artifact_sha256 or args.binary or args.driver:
            parser.error('archive qualification requires its digest and no execution tools')
        verify_retained(args.artifact.resolve(),args.artifact_sha256,args.evidence.resolve())
        return
    if not args.binary or not args.driver:
        parser.error('live qualification requires native binary and custody driver')
    binary,driver,out = (p.resolve() for p in (args.binary,args.driver,args.evidence))
    out.mkdir()
    plan = q.cli(binary,out,'plan',str(SOURCE),name='declared-plan')
    q.require(not plan.returncode and not plan.stderr, 'exact fixture must lower')
    declaration=json.loads(plan.stdout)
    q.require(not declaration['dispatch_authorized'] and not declaration['store_accessed']
              and declaration['counts']['units']==2 and declaration['counts']['primitive_word_obligations']=='16',
              'bounded plan keeps static authority separate from dispatch')
    controls = [
        ('wrong-producer','center = Statistics.center','center = Other.center','SOURCE_PROFILE',4),
        ('wrong-port','center = Statistics.center','center = Statistics.unknown','SHARED_OPERATION_PORT',3),
        ('private-truth','mean(X)','mean(X) + mu','UNBOUND_NAME',3),
        ('source-cycle','mean(X)','failed','UNBOUND_NAME',3),
        ('duplicate-draw','observe(X)','Y ~ Normal(mu, variance) : n\n        observe(X)','GENERATOR_PROFILE',4),
        ('wrong-role','output estimate : Estimate(location) = center + spread',
         'output estimate : StandardError(location) = spread','SE_ASSOCIATION',3),
        ('wrong-target','location = targets.location','location = targets.other','TARGET_BINDING',3),
        ('wrong-type','center = Statistics.center','center = observed.X','INPUT_SHAPE',3),
    ]
    source_text=SOURCE.read_text()
    for label,before,after,code,status in controls:
        q.require(before in source_text, f'{label} must mutate a real source binding')
        control=out/(label+'.sl')
        control.write_text(source_text.replace(before,after,1))
        q.refusal(q.cli(binary,out,'check',str(control),name=label),code,status)
    root=out/'occurrence'; root.mkdir(mode=0o700)
    with (out/'killed-producer.stderr').open('wb') as stderr:
        child=subprocess.Popen([driver,SOURCE,root,LABEL,'producer'],env={'PATH':'/simlang-no-host-runtimes'},
                               stdout=subprocess.PIPE,stderr=stderr)
        try:
            ready=select.select([child.stdout],[],[],45)[0]
            marker=child.stdout.readline() if ready else b''
            (out/'killed-producer.stdout').write_bytes(marker)
            q.require(marker==b'DURABLE producer\n','shared operation tasks must reach their durable reconciliation')
            prefix=q.inventory(root)
            q.require(any(p.endswith('UNIT-000001-RECONCILIATION.json') for p in prefix), 'durable producer cut')
            child.send_signal(signal.SIGKILL)
            q.require(child.wait(timeout=10)==-signal.SIGKILL,'actual Linux SIGKILL')
        finally:
            if child.poll() is None:
                child.kill()
                child.wait(timeout=10)
    args=('run','--recover',str(SOURCE),'--root',str(root),'--occurrence',LABEL)
    execution=q.cli(binary,out,*args,name='same-store-recovery')
    q.require(execution.returncode==0 and not execution.stderr, f'public recovery refused: {execution.stderr!r}')
    after=q.inventory(root)
    q.require(all(after.get(path)==stamp for path,stamp in prefix.items()), 'exact resolved prefix bytes and inode identities')
    (out/'retained-prefix.json').write_text(json.dumps(prefix,indent=2)+'\n')
    accounting=verify_release(root/STORE,execution.stdout,declaration)
    inspector=HERE.parents[1]/'tools/p6_m1_recovery_inspect.py'
    result=subprocess.run([sys.executable,'-B',inspector,'--source',SOURCE,'--root',root,'--engine',binary,'--occurrence',LABEL],
                          capture_output=True,timeout=80,check=False)
    (out/'report-inspection.stdout').write_bytes(result.stdout)
    (out/'report-inspection.stderr').write_bytes(result.stderr)
    q.require(result.returncode==0 and not result.stderr,f'independent read-only custody: {result.stderr!r}')
    custody=json.loads(result.stdout)
    q.require(custody['state']=='CompleteReportVerified' and custody['requested_aggregate_cells_projected']==3
              and custody['scientific_dispatch_by_recovery']==0 and custody['unresolved_begin_count']==0,
              'complete scientific report custody')
    changed=out/'stale-source.sl'; changed.write_text(source_text+'\n# alternative source identity\n')
    stale=q.cli(binary,out,'run','--recover',str(changed),'--root',str(root),'--occurrence',LABEL,name='stale-origin')
    q.require(stale.returncode!=0 and not stale.stdout and q.inventory(root)==after,
              'incompatible source must refuse without scientific work or store changes')
    (out/'accounting.json').write_text(json.dumps(accounting|{'independent_assertions':q.CHECKS,
       'prefix_records':len(prefix),'native_store_files':len(after),'status':'PASS'},indent=2)+'\n')
    print(f"S4B1 PASS: {q.CHECKS} independent assertions; 2 units, 16 primitive words, 3 report cells, zero replays")


if __name__=='__main__':
    main()
