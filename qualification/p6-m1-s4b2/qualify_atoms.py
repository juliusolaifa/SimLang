"""Independent qualification of scalar atoms from exact source through recovery."""
import argparse
from collections import defaultdict
from fractions import Fraction
import importlib.util
import json
import math
from pathlib import Path
import select
import signal
import statistics
import subprocess
import sys

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location('ordered_reference', HERE.parent/'p6-m1-s3a/qualify.py')
rows = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(rows)
q = rows.q


def primitives(start, size):
    numerators = []
    state = start
    for _ in range(size):
        a,b,c,d,e,f = state
        x = (1403580*b - 810728*a) % rows.MODULI[0]
        y = (527612*f - 1370589*d) % rows.MODULI[1]
        numerators.append((x-y) % rows.MODULI[0] or rows.MODULI[0])
        state = [b,c,x,e,f,y]
    return numerators,state


def verify_science(root, plan, family, stdout):
    store = root/'results/atoms'
    units = rows.read(store/'SCHEDULE.json')['units']
    parameters = {scenario['identity']: scenario['generator'] for scenario in plan['scientific']['descriptor']['scenarios']}
    cells = defaultdict(list)
    total_words = 0
    for slot,(unit,start) in enumerate(zip(units,rows.starts(20261231,len(units)),strict=True)):
        params = parameters[unit['scenario']]
        key = 'x' if family=='PointMass' else 'p'
        exact = Fraction(params[key])
        represented = float(exact)
        budget = 4 if family=='Bernoulli' and 0<exact<1 else 0
        word_list, end = primitives(start,budget)
        expected = ([float(Fraction(word,rows.MODULI[0]+1)<Fraction.from_float(represented)) for word in word_list]
                    if budget else [represented]*4)
        prefix = unit['record_prefix']
        generator = rows.read(store/(prefix+'CANDIDATE.json'))
        commit = rows.envelope(store/(prefix+'COMMIT.json'))
        invocation = generator['invocation']['descriptor']
        packet = generator['primitive_packet']['descriptor']
        port, = generator['outputs']
        actual = [q.bits(bit) for bit in port['descriptor']['value_bits']]
        q.require(generator['task_identity']==unit['generator_task'] and commit['descriptor']['attempt']['attempt']==1,
                  'original single generator for exact scientific unit')
        q.require(invocation['scalar_law_parameters']==params and invocation['scalar_sampling_profile']==params['sampler_profile']
                  and packet['contract']==params['sampler_profile'], 'source parameter and numerical contract custody')
        q.require(packet['slot']==slot and packet['seed']==20261231 and packet['start']==start and packet['end']==end,
                  'exact allocated full-stream start and successor')
        q.require(packet['numerators']==word_list and packet['steps']==packet['budget']==packet['offset_end']==budget
                  and packet['offset_start']==0 and generator['primitive_words_consumed']==budget,
                  'exact degenerate or interior primitive span')
        q.require(actual==expected and unit['replicate'] in {1,2} and len(actual)==4,
                  'exact atom result or independent represented Bernoulli decision')
        q.require(port['descriptor']['type']['domain']==('Real' if family=='PointMass' else 'Natural'),
                  'scientific output type must preserve registered result domain')
        consumer = {}
        for path in sorted(store.glob(prefix+'CONSUMER-*-CANDIDATE.json')):
            item = rows.read(path)
            task = item['task']
            accepted = rows.envelope(path.with_name(path.name.replace('-CANDIDATE','-COMMIT')))
            detail = item['result']['value']
            q.require(item['primitive_words_consumed']==0 and item['parent_generator_commit']==commit['identity'],
                      'consumer provenance and zero additional randomization')
            for receipt in item['inputs']:
                witness=receipt['descriptor']
                if witness['edge']['name']=='@target_identity':
                    q.require(witness['value'] is None and not witness['provenance']['numerical_truth_access'],
                              'protected truth inaccessible to consumer')
            if task['kind']=='observation':
                q.require([q.bits(bit) for bit in detail['value_bits']]==expected,'authenticated ordered observed release')
            elif task['kind']=='output':
                q.require(q.bits(detail['bits'])==statistics.mean(expected),'independent sample estimator')
            consumer[(task['kind'],task['name'])]=accepted['identity']
        q.require(set(consumer)=={('observation','X'),('input','X'),('output','estimate')}, 'no duplicated generation or evaluation consumer')
        cells[unit['scenario']].append(statistics.mean(expected)-represented)
        total_words+=budget
    report_path, = store.glob('REPORT-*.json')
    q.require(report_path.read_bytes()+b'\n'==stdout,'public report equals sealed immutable scientific report')
    report=rows.read(report_path)
    q.require(report['scientific_units_completed']==len(units) and report['evaluation_tasks_completed']==len(units),
              'complete denominator and exactly one contribution per scientific unit')
    for row in report['tables'][0]['rows']:
        cell,=row['cells']
        q.require(cell['status']=='Available' and cell['denominator']==2
                  and math.isclose(q.bits(cell['value']['bits']),statistics.mean(cells[row['scenario']]),abs_tol=1e-15),
                  'independent scientific report arithmetic')
    events,_ = rows.verify_chain(store)
    return {'units':len(units),'observations':4*len(units),'primitive_words':total_words,
            'contributions':len(units),'report_cells':len(cells),'events':events,'report_sha256':q.sha(report_path.read_bytes())}


def run_family(binary,driver,out,family):
    dest=out/family; dest.mkdir()
    source=HERE/f'Atom{family}.sl'
    label='s4b2-'+family.lower()
    plan=q.cli(binary,dest,'plan',str(source),name='plan')
    q.require(plan.returncode==0 and not plan.stderr,f'atom plan refused: {plan.stderr!r}')
    declaration=json.loads(plan.stdout)
    q.require(not declaration['dispatch_authorized'] and not declaration['store_accessed']
              and declaration['randomization_words_consumed']==0,'static planning is nondispatch')
    q.require(declaration['counts']['primitive_word_obligations']==('0' if family=='PointMass' else '8'),
              'source-derived primitive exposure before dispatch')
    root=dest/'root';root.mkdir(mode=0o700)
    with (dest/'cut.stderr').open('wb') as stderr:
        child=subprocess.Popen([driver,source,root,label,'producer'],stdout=subprocess.PIPE,
                               stderr=stderr,env={'PATH':'/simlang-no-host-runtimes'})
        try:
            ready=select.select([child.stdout],[],[],45)[0]
            line=child.stdout.readline() if ready else b''
            (dest/'cut.stdout').write_bytes(line)
            q.require(line==b'DURABLE producer\n','original scoped producer reconciliation reached')
            prefix=q.inventory(root)
            child.send_signal(signal.SIGKILL)
            q.require(child.wait(timeout=10)==-signal.SIGKILL,'actual Linux process loss')
        finally:
            if child.poll() is None:
                child.kill();child.wait(timeout=10)
    (dest/'retained-prefix.json').write_text(json.dumps(prefix,indent=2)+'\n')
    result=q.cli(binary,dest,'run','--recover',str(source),'--root',str(root),'--occurrence',label,name='native-recovery')
    q.require(result.returncode==0 and not result.stderr,f'public recovery failed: {result.stderr!r}')
    after=q.inventory(root)
    q.require(prefix and all(after.get(k)==value for k,value in prefix.items()),'same-store original prefix bytes and inodes')
    inspector=HERE.parents[1]/'tools/p6_m1_recovery_inspect.py'
    read=subprocess.run([sys.executable,'-B',inspector,'--source',source,'--root',root,'--engine',binary,'--occurrence',label],
                        capture_output=True,timeout=45,check=False)
    (dest/'report-inspection.stdout').write_bytes(read.stdout)
    (dest/'report-inspection.stderr').write_bytes(read.stderr)
    q.require(read.returncode==0 and not read.stderr,f'live independent report inspection: {read.stderr!r}')
    custody=json.loads(read.stdout)
    q.require(custody['state']=='CompleteReportVerified' and custody['scientific_dispatch_by_recovery']==0
              and custody['original_store_stamps_verified'],'complete live authenticated report and durable custody')
    summary=verify_science(root,declaration,family,result.stdout)
    stale=dest/'stale.sl';stale.write_text(source.read_text()+'\n# changed original source identity\n')
    refusal=q.cli(binary,dest,'run','--recover',str(stale),'--root',str(root),'--occurrence',label,name='stale-source')
    q.require(refusal.returncode!=0 and not refusal.stdout and q.inventory(root)==after,'wrong source cannot reuse original evidence')
    return summary|{'prefix_records':len(prefix),'scientific_replays':0}


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    for arg in ('binary','driver','evidence'):
        parser.add_argument('--'+arg,type=Path,required=True)
    args=parser.parse_args()
    binary,driver,out=(p.resolve() for p in (args.binary,args.driver,args.evidence))
    out.mkdir()
    source=(HERE/'AtomBernoulli.sl').read_text()
    controls=[('negative-p','[0, 0.5, 1]','[-0.1, 0.5, 1]','LAW_PARAMETER_DOMAIN'),
              ('above-one','[0, 0.5, 1]','[0, 0.5, 1.1]','LAW_PARAMETER_DOMAIN'),
              ('rounded-endpoint','[0, 0.5, 1]','[0, 0.999999999999999999, 1]','LAW_PARAMETER_UNRESOLVED'),
              ('unsupported-shape','Bernoulli(p) : n','Bernoulli(p)','LAW_RESULT_SHAPE'),
              ('unregistered-family','Bernoulli(p) : n','Gamma(1, 1) : n','SAMPLER_PROFILE'),
              ('private-parameter','Bernoulli(p) : n','Bernoulli(observed.X) : n','AMBIENT_SOURCE')]
    for name,before,after,code in controls:
        path=out/(name+'.sl');path.write_text(source.replace(before,after,1))
        result=q.cli(binary,out,'check',str(path),name=name)
        q.require(result.returncode!=0 and not result.stdout
                  and json.loads(result.stderr)['code']==code,'exact nondispatch refusal '+name)
    accounting={family:run_family(binary,driver,out,family) for family in ('PointMass','Bernoulli')}
    (out/'accounting.json').write_text(json.dumps(accounting|{'independent_assertions':q.CHECKS,'status':'PASS'},indent=2)+'\n')
    print(f'S4B2C1 atom sampling PASS: {q.CHECKS} independent assertions; 8 units, 32 observations, 8 words, zero replays')


if __name__=='__main__':
    main()
