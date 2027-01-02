"""Check bounded discrete inverse sampling and native queries with independent probability sums."""
import argparse
from collections import defaultdict
from decimal import Decimal, localcontext
from fractions import Fraction
import json
import math
from pathlib import Path
import select
import signal
import statistics
import subprocess
import sys

from qualify_atoms import HERE, primitives, q, rows


def probabilities(family, parameter):
    if family == 'Binomial':
        p = Decimal.from_float(float(parameter))
        return [Decimal(math.comb(7, k)) * p**k * (1-p)**(7-k) for k in range(8)]
    rate = Decimal.from_float(float(parameter))
    term = (-rate).exp()
    terms = [term]
    for k in range(1, 1500):
        term = term * rate / k
        terms.append(term)
    return terms


def inverse(probabilities, u):
    threshold = Decimal.from_float(u)
    total = Decimal(0)
    for k, probability in enumerate(probabilities):
        below, total = total, total+probability
        if threshold <= total:
            q.require(min(threshold-below, total-threshold) > Decimal('1e-11'),
                      'independent inverse fixture is separated from its neighboring jumps')
            return k
    raise AssertionError('reference truncation did not enclose requested quantile')


def verify(root, plan, family, report_bytes):
    store = root/'results/discrete'
    units = rows.read(store/'SCHEDULE.json')['units']
    params = {s['identity']: s['generator'] for s in plan['scientific']['descriptor']['scenarios']}
    reports = defaultdict(list)
    words = 0
    query_parameter = Fraction(3,8) if family == 'Binomial' else Fraction(7,2)
    weights = probabilities(family, query_parameter)
    expected = {
        'mass_at': float(weights[2]), 'mass_outside': 0.0, 'cdf_at': float(sum(weights[:3])),
        'quantile_lo': inverse(weights, 0.05), 'quantile_hi': inverse(weights, 0.99),
        'law_mean': 7*float(query_parameter) if family == 'Binomial' else 3.5,
        'law_variance': 7*float(query_parameter)*(1-float(query_parameter)) if family == 'Binomial' else 3.5,
        'endpoint': 1.0,
    }
    for slot, (unit, initial) in enumerate(zip(units,rows.starts(20261231,len(units)),strict=True)):
        parameter = params[unit['scenario']]
        rate = Fraction(parameter['p' if family == 'Binomial' else 'rate'])
        degenerate = rate in (0,1) if family == 'Binomial' else rate == 0
        budget = 0 if degenerate else 4
        draws, successor = primitives(initial, budget)
        if degenerate:
            sample = [int(7*rate) if family == 'Binomial' else 0]*4
        else:
            table = probabilities(family, rate)
            multiplier = float(Fraction(1, rows.MODULI[0]+1))
            sample = [inverse(table, word*multiplier) for word in draws]
        prefix = unit['record_prefix']
        record = rows.read(store/(prefix+'CANDIDATE.json'))
        packet = record['primitive_packet']['descriptor']
        value = record['outputs'][0]['descriptor']
        commit = rows.envelope(store/(prefix+'COMMIT.json'))
        q.require(record['task_identity'] == unit['generator_task']
                  and commit['descriptor']['attempt']['attempt'] == 1
                  and record['invocation']['descriptor']['scalar_law_parameters'] == parameter,
                  'exact source-declared law and original candidate-to-unit identity')
        q.require(packet['start'] == initial and packet['end'] == successor and packet['slot'] == slot
                  and packet['numerators'] == draws and packet['steps'] == packet['budget'] == budget
                  and packet['offset_start'] == 0 and packet['offset_end'] == budget
                  and packet['contract'] == parameter['sampler_profile'], 'exact primitive stream and budget custody')
        q.require([q.bits(bits) for bits in value['value_bits']] == sample
                  and value['type']['domain'] == 'Natural', 'independent inverse and represented integer support')
        verified_ports = set()
        for path in store.glob(prefix+'CONSUMER-*-CANDIDATE.json'):
            consumer = rows.read(path)
            task, detail = consumer['task'], consumer['result']
            q.require(detail['status'] == 'Available' and consumer['primitive_words_consumed'] == 0
                      and consumer['parent_generator_commit'] == commit['identity'],
                      'source-authorized consumers share the immutable scientific generator')
            for receipt in consumer['inputs']:
                bound = receipt['descriptor']
                if bound['edge']['name'] == '@target_identity':
                    q.require(bound['value'] is None and not bound['provenance']['numerical_truth_access'],
                              'no protected truth passed to a method')
            if task['kind'] == 'output':
                name = task['name']
                ref = statistics.mean(sample) if name == 'estimate' else expected[name]
                q.require(name not in verified_ports and math.isclose(q.bits(detail['value']['bits']), ref,
                          rel_tol=5e-13, abs_tol=0.0), f'independent native output oracle: {name}')
                verified_ports.add(name)
        q.require(verified_ports == {'estimate', *expected}, 'all distinct original output ports verified')
        words += budget
        reports[unit['scenario']].append(statistics.mean(sample) - float(rate*(7 if family=='Binomial' else 1)))
    report, = store.glob('REPORT-*.json')
    q.require(report.read_bytes()+b'\n' == report_bytes, 'scientific publication equals the original sealed report')
    descriptor = rows.read(report)
    q.require(descriptor['scientific_units_completed'] == len(units) == 6
              and descriptor['evaluation_tasks_completed'] == 54 and len(reports) == 3,
              'complete scientific cohort and all requested evaluation contributions')
    seen = set()
    for table in descriptor['tables']:
        for row in table['rows']:
            for cell in row['cells']:
                scenario, name = row['scenario'], cell['evaluation_name']
                ref = statistics.mean(reports[scenario]) if name == 'Bias' else expected[name.removeprefix('q_')]
                q.require(cell['status']=='Available' and cell['denominator']==2 and (scenario,name) not in seen
                          and math.isclose(q.bits(cell['value']['bits']), ref, rel_tol=5e-13, abs_tol=0.0),
                          f'independent complete-cohort report cell {name}')
                seen.add((scenario,name))
    q.require(len(seen)==27 and words==(8 if family=='Binomial' else 16),
              'exact report roster and overall primitive exposure')
    events, tip = rows.verify_chain(store)
    return {'units':len(units),'observations':4*len(units),'primitive_words':words,
            'contributions':54,'report_cells':len(seen),'events':events,'tip':tip,
            'report_sha256':q.sha(report.read_bytes()), 'scientific_replays':0}


def run_family(family, binary, driver, out):
    dest = out/family
    dest.mkdir()
    source = HERE/f'Discrete{family}.sl'
    label = 's4b2-'+family.lower()
    plan = q.cli(binary,dest,'plan',str(source),name='plan')
    q.require(plan.returncode==0 and not plan.stderr, f'exact {family} source plan')
    declared = json.loads(plan.stdout)
    q.require(not declared['dispatch_authorized'] and not declared['store_accessed']
              and not declared['randomization_words_consumed']
              and declared['counts']['primitive_word_obligations']==('8' if family=='Binomial' else '16'),
              'exact scientific word prescription before dispatch')
    root = dest/'root'
    root.mkdir(mode=0o700)
    with (dest/'cut.stderr').open('wb') as stderr:
        child = subprocess.Popen([driver, source, root, label, 'producer'], stdout=subprocess.PIPE, stderr=stderr,
                                 env={'PATH':'/simlang-no-host-runtimes'})
        try:
            ready = select.select([child.stdout],[],[],45)[0]
            line = child.stdout.readline() if ready else b''
            (dest/'cut.stdout').write_bytes(line)
            q.require(line==b'DURABLE producer\n','original native producer reached durable reconciliation')
            child.send_signal(signal.SIGKILL)
            q.require(child.wait(timeout=10)==-signal.SIGKILL,'actual Linux process loss')
        finally:
            if child.poll() is None:
                child.kill()
                child.wait(timeout=10)
    before = q.inventory(root)
    (dest/'retained-prefix.json').write_text(json.dumps(before,indent=2)+'\n')
    result = q.cli(binary,dest,'run','--recover',str(source),'--root',str(root),'--occurrence',label,name='recovered')
    after = q.inventory(root)
    q.require(result.returncode==0 and not result.stderr and before
              and all(after.get(path)==stamp for path,stamp in before.items()),
              f'public same-build recovery preserves original files: {result.stderr!r}')
    inspector = subprocess.run([sys.executable,'-B',HERE.parents[1]/'tools/p6_m1_recovery_inspect.py',
                                '--source',source,'--root',root,'--engine',binary,'--occurrence',label],
                               capture_output=True, timeout=45, check=False)
    (dest/'inspection.stdout').write_bytes(inspector.stdout)
    (dest/'inspection.stderr').write_bytes(inspector.stderr)
    q.require(inspector.returncode==0 and not inspector.stderr, f'independent Linux report custody: {inspector.stderr!r}')
    live = json.loads(inspector.stdout)
    q.require(live['state']=='CompleteReportVerified' and live['scientific_dispatch_by_recovery']==0
              and live['requested_aggregate_cells_projected']==27,'complete immutable projection and zero replay')
    with localcontext() as context:
        context.prec = 80
        return verify(root,declared,family,result.stdout) | {'prefix_records':len(before)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('binary','driver','evidence'):
        parser.add_argument('--'+name,type=Path,required=True)
    args = parser.parse_args()
    binary, driver, out = (path.resolve() for path in (args.binary,args.driver,args.evidence))
    out.mkdir()
    for control, family, before, after, code in (
        ('fractional-count','Binomial','Binomial(7, p)','Binomial(2.5, p)','LAW_PARAMETER_DOMAIN'),
        ('outside-count','Binomial','Binomial(7, p)','Binomial(4097, p)','LAW_PARAMETER_UNRESOLVED'),
        ('probability','Binomial','Binomial(7, p)','Binomial(7, 1.1)','LAW_PARAMETER_DOMAIN'),
        ('negative-rate','Poisson','Poisson(p)','Poisson(-1)','LAW_PARAMETER_DOMAIN'),
        ('upper-rate','Poisson','Poisson(p)','Poisson(1024.01)','LAW_PARAMETER_UNRESOLVED'),
        ('lower-rate','Poisson','Poisson(p)','Poisson(0.0000000001)','LAW_PARAMETER_UNRESOLVED'),
        ('dependency','Poisson','Poisson(p)','Poisson(observed.X)','AMBIENT_SOURCE'),
    ):
        source = (HERE/f'Discrete{family}.sl').read_text()
        path = out/(control+'.sl')
        path.write_text(source.replace(before,after,1))
        result = q.cli(binary,out,'check',str(path),name=control)
        q.require(result.returncode!=0 and not result.stdout and json.loads(result.stderr)['code']==code,
                  'exact nondispatch refusal '+control)
    accounting = {family:run_family(family,binary,driver,out) for family in ('Binomial','Poisson')}
    (out/'accounting.json').write_text(json.dumps(accounting|{'status':'PASS','independent_assertions':q.CHECKS},
                                                  indent=2)+'\n')
    print(f'S4B2C2 discrete probability PASS: {q.CHECKS} independent assertions; 12 units, 24 words, zero replays')


if __name__ == '__main__':
    main()
