"""Qualify the existing atom query occurrence without modifying or recreating it."""
import argparse
from collections import defaultdict
from fractions import Fraction
import json
from pathlib import Path
import stat
import tempfile
import zipfile

from qualify_atoms import HERE, q, rows
from p6_m1_recovery_inspect import identity, verify_report

ORIGINAL_COMMIT = 'cb5c338767169617418e44d56b9d463031526255'
ORIGINAL_DIGEST = 'dfc28b4b99a32c44817ab32bd0aff279ccde458762a540510a5a1f4af017cfbd'


def verify_directory(original, out):
    queries = original / 'queries'
    store = queries / 'root/results/atom-queries'
    root_path = queries / 'root/ROOT.json'
    root = json.loads(root_path.read_bytes())
    q.require(root['identity'] == identity('simlang/occurrence/root-owner/v1', root['descriptor']),
              'exact root-owner identity')
    registration = rows.envelope(store / 'REGISTRATION.json')
    original_preparation = registration['descriptor']['preparation']
    preparation = original_preparation['descriptor']
    checked = json.loads(preparation['checked_document_json'])
    source = (HERE / 'AtomLawQueries.sl').read_bytes()
    q.require(original_preparation['identity'] == root['descriptor']['preparation_identity']
              and original_preparation['identity'] == identity('simlang/occurrence/preparation/v1', preparation)
              and preparation['engine_build'] == ORIGINAL_COMMIT
              and checked['source']['raw_sha256'] == q.sha(source)
              and checked['source']['text'].encode() == source, 'exact original build and source provenance')
    for name, code in [('wrong-law','LAW_QUERY_PROFILE'), ('wrong-threshold','LAW_QUERY_PROFILE'),
                       ('endpoint-quantile','QUANTILE_PROFILE'), ('invalid-constructor','LAW_PARAMETER_DOMAIN'),
                       ('invalid-shape','LAW_PARAMETER_TYPE')]:
        q.require(int((queries/f'{name}.exit').read_text()) != 0
                  and not (queries/f'{name}.stdout').read_bytes()
                  and json.loads((queries/f'{name}.stderr').read_bytes())['code'] == code,
                  f'exact retained nondispatch refusal: {name}')

    report_path, = store.glob('REPORT-*.json')
    report = rows.envelope(report_path)
    master_bytes = report_path.read_bytes() + b'\n'
    for name in ('queries', 'recovered'):
        q.require((queries/f'{name}.exit').read_text().strip() == '0'
                  and not (queries/f'{name}.stderr').read_bytes()
                  and (queries/f'{name}.stdout').read_bytes() == master_bytes,
                  f'original public Linux {name} returned the exact scientific report')
    snapshot, = store.glob('SNAPSHOT-*.json')
    report_cells = verify_report(report, rows.envelope(snapshot), checked['report_request'],
                                 preparation['report_request'])
    q.require(report_cells == 13, 'complete source-requested report projection')
    intent_path, = store.glob('RECOVERY-*-INTENT.json')
    commit_path, = store.glob('RECOVERY-*-COMMIT.json')
    intent = rows.envelope(intent_path)
    commit = rows.envelope(commit_path)
    before, after = intent['descriptor'], commit['descriptor']
    binding = before['binding']
    q.require(binding == after['binding']
              and binding['engine_build'] == ORIGINAL_COMMIT
              and binding['source_binding_identity'] == preparation['source_inspection_binding']
              and binding['registration_identity'] == registration['identity']
              and binding['root_reservation_identity'] == root['identity']
              and binding['original_frontier_identity'] == report['identity']
              and binding['original_frontier_ordinal'] == report['descriptor']['event_ordinal'],
              'original build, root, source and complete report frontier bind the recovery')
    q.require(before['predecessor'] == report['identity']
              and after['predecessor'] == intent['identity']
              and before['attempt_identity'] == after['attempt_identity']
              and after['status'] == 'OriginalCustodyReacquired'
              and after['scientific_attempts'] == after['primitive_words_consumed'] == 0,
              'qualified recovery appends only custody events with zero scientific replay')
    events, tip = rows.verify_chain(store)
    q.require(tip == commit['identity'] and events == report['descriptor']['event_ordinal'] + 2,
              'complete original chain followed immediately by the intent and commit')

    a, p = Fraction(-5, 4), Fraction(1, 4)
    expected = {
        'PointMassValue': ('point_mass', 1), 'PointOutside': ('point_outside', 0),
        'PointCDF': ('point_cdf', 1), 'PointQuantile': ('point_quantile', a),
        'PointMean': ('point_mean', a), 'PointVariance': ('point_variance', 0),
        'BernoulliMass': ('bernoulli_mass', 1-p), 'BernoulliOutside': ('bernoulli_outside', 0),
        'BernoulliCDF': ('bernoulli_cdf', 1-p), 'BernoulliTie': ('bernoulli_tie', 0),
        'BernoulliAbove': ('bernoulli_above', 1), 'BernoulliMean': ('bernoulli_mean', p),
        'BernoulliVariance': ('bernoulli_variance', p*(1-p)),
    }
    units = rows.read(store/'SCHEDULE.json')['units']
    q.require(len(units) == 2 and {unit['replicate'] for unit in units} == {1,2},
              'all and only the original two deterministic units')
    for unit in units:
        prefix = unit['record_prefix']
        producer = rows.read(store/(prefix+'CANDIDATE.json'))
        generator_commit = rows.envelope(store/(prefix+'COMMIT.json'))
        packet = producer['primitive_packet']['descriptor']
        q.require(producer['task_identity'] == unit['generator_task']
                  and packet['steps'] == packet['budget'] == packet['offset_end'] == 0
                  and packet['start'] == packet['end'] and not packet['numerators']
                  and producer['outputs'][0]['descriptor']['value_bits'] == ['0000000000000000']*2,
                  'one original zero-word producer per exact unit')
        records = defaultdict(dict)
        for path in store.glob(prefix+'CONSUMER-*-CANDIDATE.json'):
            item = rows.read(path)
            task, result = item['task'], item['result']
            q.require(result['status'] == 'Available' and item['primitive_words_consumed'] == 0
                      and item['parent_generator_commit'] == generator_commit['identity']
                      and item['engine_build'] == ORIGINAL_COMMIT
                      and task['name'] not in records[task['kind']], 'original zero-word typed consumer')
            records[task['kind']][task['name']] = result['value']
        q.require(set(records['local']) == {'P', 'B'}
                  and records['local']['P']['source_parameter'] == '-5/4'
                  and records['local']['P']['represented_parameter'] == 'bff4000000000000'
                  and records['local']['B']['source_parameter'] == '1/4'
                  and records['local']['B']['represented_parameter'] == '3fd0000000000000',
                  'exact source parameters and represented-law receipts')
        q.require(set(records['output']) == {port for port, _ in expected.values()},
                  'exact source-authored available output roster')
        for port, value in expected.values():
            q.require(q.bits(records['output'][port]['bits']) == float(value),
                      f'independent exact arithmetic per unit: {port}')
    observed = report['descriptor']
    q.require(observed['scientific_units_completed'] == 2 and observed['evaluation_tasks_completed'] == 26,
              'complete arithmetic cohort and all contribution obligations')
    for table in observed['tables']:
        for row in table['rows']:
            for cell in row['cells']:
                name = cell['evaluation_name']
                _, value = expected.pop(name)
                q.require(cell['status'] == 'Available' and cell['denominator'] == 2
                          and q.bits(cell['value']['bits']) == float(value), f'exact rational report oracle: {name}')
    q.require(not expected, 'all law queries independently verified')
    (out/'verified-native-report.json').write_bytes(report_path.read_bytes())
    return {'deterministic_units_retained': 2, 'new_scientific_units': 0, 'primitive_words': 0,
            'scientific_replays': 0, 'ledger_events': events, 'ledger_tip': tip, 'report_cells': report_cells,
            'contributions': 26, 'report_sha256': q.sha(report_path.read_bytes())}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--artifact', type=Path, required=True)
    parser.add_argument('--evidence', type=Path, required=True)
    args = parser.parse_args()
    args.evidence.mkdir(parents=True, exist_ok=True)
    q.require(q.sha(args.artifact.read_bytes()) == ORIGINAL_DIGEST, 'exact original Actions publication')
    with tempfile.TemporaryDirectory() as temp, zipfile.ZipFile(args.artifact) as archive:
        original = Path(temp)
        names = set()
        for member in archive.infolist():
            path = Path(member.filename)
            q.require(not path.is_absolute() and '..' not in path.parts and path not in names
                      and not stat.S_ISLNK(member.external_attr >> 16), 'unique portable archive entry')
            names.add(path)
        archive.extractall(original)
        manifest = original/'EVIDENCE.sha256'
        files = {path.relative_to(original) for path in original.rglob('*') if path.is_file() and path != manifest}
        for line in manifest.read_text().splitlines():
            digest, relative = line.split('  ', 1)
            path = Path(relative)
            q.require(path in files and q.sha((original/path).read_bytes()) == digest, f'original file digest: {path}')
            files.remove(path)
        q.require(not files, 'complete original evidence manifest')
        summary = verify_directory(original, args.evidence)
    accounting = summary | {'status': 'PASS', 'independent_assertions': q.CHECKS}
    (args.evidence/'accounting.json').write_text(json.dumps(accounting, indent=2)+'\n')
    print(f'S4B2C1 retained atom queries PASS: {q.CHECKS} independent assertions; original report and zero scientific replay')


if __name__ == '__main__':
    main()
