"""Verify the complete original A3 against independent arithmetic and frozen evidence."""
import csv
from collections import defaultdict
import importlib.util
import json
import math
from pathlib import Path

from registered_rows import verify_registered_rows

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location('metrics', HERE.parent / 'p6-m1-s3d4b/qualify.py')
metrics = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(metrics)
q, rows, fits = metrics.q, metrics.rows, metrics.fits
close = metrics.close


def unique_fields(items):
    q.require(len({key for key, _ in items}) == len(items), 'duplicate immutable report field')
    return dict(items)


def load_table(name):
    with (HERE / 'reference/A3' / name).open(newline='') as source:
        return list(csv.DictReader(source, delimiter='\t'))


def read_consumers(store, unit, y, predictors):
    records = {}
    for path in sorted(store.glob(unit['record_prefix']+'CONSUMER-*-CANDIDATE.json')):
        envelope = rows.envelope(path)
        item = envelope['descriptor']
        commit = rows.envelope(path.with_name(path.name.replace('-CANDIDATE', '-COMMIT')))
        payload = commit['descriptor']['payload']
        q.require(payload['identity'] == envelope['identity'] and payload['sha256'] == q.sha(path.read_bytes())
                  and commit['descriptor']['attempt'] == 1, 'authentic first-attempt consumer record')
        proof = {p['descriptor']['edge']['name']: p['descriptor'] for p in item['inputs']}
        if '@target_identity' in proof:
            q.require(proof['@target_identity']['value'] is None, 'protected target value leaked')
        task = item['task']
        owner = task['method_owner']
        key = (owner.rsplit('|',1)[-1].split(':',1)[-1] if owner else None, task['kind'], task['name'])
        q.require(key not in records, f'duplicate same-unit consumer {key}')
        records[key] = (item['result'], commit['identity'], proof)
    for name, values in [('x', predictors), ('y', y)]:
        obs = records[(None, 'observation', name)][0]
        q.require(obs['status'] == 'Available' and [q.bits(x) for x in obs['value']['value_bits']] == values,
                  f'observed {name} differs from registered rows')
    return records


def verified_fit(records, owner, fit_name, y, gaussian, full):
    result, fit_commit, fit_proofs = records[(owner, 'local', fit_name)]
    for operand in ('model','x','y'):
        _, consumer_id, input_proof = records[(owner,'input',operand)]
        q.require(fit_proofs[operand]['provenance']['identity'] == consumer_id, 'fit selected wrong committed operand')
        if operand in ('x','y'):
            q.require(input_proof[operand]['provenance']['identity'] == records[(None,'observation',operand)][1],
                      'fit received a different observed operand')
    midpoint = len(y) // 2
    g1, g2 = math.fsum(y[:midpoint]), math.fsum(y[midpoint:])
    exists = gaussian or ((g1 > 0 and g2 > 0) if full else g1+g2 > 0)
    fit = result['value']
    if not exists:
        q.require(result['code'] == 'FIT_NO_FINITE_POISSON_MLE'
                  or (fit and fit['reason'] == 'FIT_NO_FINITE_POISSON_MLE'), 'expected Poisson finite-MLE refusal')
        return None, None, fit_commit, None
    q.require(result['status'] == 'Available' and fit['kind'] == 'registered_regression_fit'
              and fit['status'] == 'Available' and fit['rows'] == len(y)
              and fit['model_rank'] == (2 if full else 1) and fit['residual_df'] == len(y)-fit['model_rank']
              and fit['model'] == ('full' if full else 'intercept_only')
              and fit['family'] == ('gaussian_identity' if gaussian else 'poisson_log'),
              'unexpected fit status, rank, family or profile')
    expected, expected_se = fits.independent_fit(y, gaussian, full)
    for i, (name, term) in enumerate(zip(('intercept','slope'), fit['coefficients'], strict=True)):
        estimated = full or i == 0
        q.require(term['coordinate'] == name and term['estimated'] is estimated, 'wrong ordered coefficient role')
        close(q.bits(term['bits']), expected[i], f'{owner}/{fit_name}/{name}')
        if estimated:
            close(q.bits(term['se_bits']), expected_se, f'{owner}/{fit_name}/{name}/SE')
        else:
            q.require(term['bits'] == '0000000000000000' and term['se_bits'] is None, 'fixed slope is not exact +0 with absent SE')
    return expected, expected_se, fit_commit, fit


def verify_projections(records, owner, fit_name, se_name, fit, fit_commit):
    point, point_commit, point_inputs = records[(owner,'output','point')]
    se, _, se_inputs = records[(owner,'output',se_name)]
    q.require(point_inputs[fit_name]['provenance']['identity'] == fit_commit
              and se_inputs[fit_name]['provenance']['identity'] == fit_commit
              and se_inputs['@estimated_output']['provenance']['identity'] == point_commit,
              'point, SE and original fit identities differ')
    if fit is None:
        q.require(point['value'] is None and se['value'] is None, 'unavailable estimator published numeric output')
        return
    q.require(point['status'] == se['status'] == 'Available'
              and point['value']['value_bits'] == [c['bits'] for c in fit['coefficients']]
              and se['value']['coordinates'] == [{k:c[k] for k in ('coordinate','estimated','se_bits')}
                                                   for c in fit['coefficients']], 'fit projection or SE bits differ')


def verify_commits(store, cohorts, count):
    commits = {}
    for path in store.glob('EVALUATION-*-COMMIT.json'):
        commit = rows.envelope(path)
        cd = commit['descriptor']
        candidate = rows.envelope(path.with_name(path.name.replace('-COMMIT','-CANDIDATE')))
        datum = candidate['descriptor']
        q.require(cd['candidate_identity'] == candidate['identity'] and cd['result'] == datum['result']
                  and cd['contribution_key'] == datum['contribution_key']
                  and datum['primitive_words_consumed'] == datum['method_invocations'] == 0,
                  'evaluation repeated a scientific operation or changed candidate identity')
        q.require(datum['unit_index'] in cohorts[datum['scenario']], 'evaluation on wrong scientific unit')
        commits[commit['identity']] = datum
    q.require(len(commits) == count and len({d['contribution_key'] for d in commits.values()}) == count,
              'incomplete or duplicate contribution cohort')
    return commits


def check_links(cell, commits, unit_indexes):
    order = []
    for group in cell['contribution_commits']:
        q.require([c['unit_index'] for c in group] == unit_indexes, 'report ordered contribution cohort differs')
        producers = set()
        for link in group:
            data = commits[link['commit_identity']]
            selection = data['selection']
            producers.add(selection['operand_grant']['producer'])
            q.require(data['task_identity'] == link['task_identity'] and data['unit_index'] == link['unit_index']
                      and selection['reference_target']['identity'] == cell['target'], 'report selected a different unit or target')
        q.require(len(producers) == 1 and producers <= set(cell['method_producers']), 'report producer differs')
        order.extend(producers)
    if len(order) == len(cell['method_producers']):
        q.require(order == cell['method_producers'], 'paired producer order differs')


def joint_covariance(values):
    centered = [[a - b for a,b in zip(row, metrics.moment(values), strict=True)] for row in values]
    denom = len(values)*(len(values)-1)
    return [[math.fsum(row[i]*row[j] for row in centered)/denom for j in range(len(centered[0]))]
            for i in range(len(centered[0]))]


def compare_components(actual, expected, label):
    for a,b in zip(actual, expected, strict=True):
        close(a,b,label)


def verify_report(desc, cohorts, errors, failures, reference_scenarios, commits):
    r_cells = {(item['scenario'],item['request']):item for item in load_table('scientific-report.tsv')}
    q.require(len(r_cells) == 128, 'frozen A3 report cell count')
    checked = []
    for row in desc['tables'][0]['rows']:
        scenario = row['scenario']
        values = errors[scenario]
        is_gaussian = reference_scenarios[scenario][1]
        expected = metrics.oracle(values) if is_gaussian else {
            model+'Failure': [math.fsum(flags)/4] for model, flags in failures[scenario].items()}
        q.require(len(row['cells']) == 16 and len({c['evaluation_name'] for c in row['cells']}) == 16,
                  'original A3 request coverage differs')
        for cell in row['cells']:
            name = cell['evaluation_name']
            label = f'{scenario}/{name}'
            frozen = r_cells.pop((reference_scenarios[scenario][0],name))
            check_links(cell, commits, cohorts[scenario])
            if name not in expected:
                q.require(frozen['status'] == 'Withheld' and cell['status'] == 'Withheld'
                          and cell['value'] is None and cell['denominator'] is None
                          and cell['reason'] in ('unconditional_finite_estimator_not_defined',
                                                 'no_registered_structured_uncertainty_model'), label)
                checked.append((scenario,name,'Withheld',None))
                continue
            q.require(cell['status'] == 'Available' and cell['denominator'] == int(frozen['denominator']) == 4,
                      f'{label} availability or denominator differs')
            q.require(frozen['status'] == ('ModelBasedMCSEAvailable' if name.endswith('MCSE') else 'Available'), label)
            actual = metrics.components(cell['value'])
            compare_components(actual, expected[name], label)
            reference = [float(x) for x in frozen['value'].split(',')]
            if name in ('FullMSE','RestrictedMSE'):
                q.require(reference[1] == reference[2], 'R reference matrix symmetry')
                reference = [reference[0], reference[1], reference[3]]
            compare_components(actual, reference, label+' frozen R')
            if name.endswith('RMSE'):
                close(q.bits(cell['quadratic_risk']['bits']), float(frozen['quadratic_risk']), label+' risk')
            if name.endswith('MCSE'):
                mode = 'Restricted' if name.startswith('Restricted') else 'Full'
                uncertainty = cell['uncertainty']
                vectors = values[mode]
                if name == 'BiasDifferenceMCSE':
                    vectors = [tuple(a-b for a,b in zip(u,v,strict=True))
                               for u,v in zip(values['Full'],values['Restricted'],strict=True)]
                if name in ('FullMSEMCSE','RestrictedMSEMCSE'):
                    vectors = [(a*a,a*b,b*b) for a,b in vectors]
                if name.endswith('RMSEMCSE'):
                    variance = joint_covariance([(a*a+b*b,) for a,b in vectors])[0][0]
                    close(q.bits(uncertainty['quadratic_risk_mc_variance_bits']), variance, label+' risk variance')
                else:
                    axes = ['11','12','22'] if name.endswith('MSEMCSE') else ['intercept','slope']
                    q.require(uncertainty['coordinates'] == axes and uncertainty['method']
                              == 'sample_covariance_divided_by_replication_count', 'wrong MCSE coordinate semantics')
                    for left,right in zip(uncertainty['covariance_of_mean_bits'], joint_covariance(vectors), strict=True):
                        compare_components([q.bits(x) for x in left], right, label+' covariance of mean')
            checked.append((scenario,name,'Available',actual))
    q.require(len(checked) == 128 and not r_cells, 'not all frozen A3 cells were consumed once')
    return checked


def verify(store, plan, desc, out):
    units = verify_registered_rows(q, rows, store, plan, 20260303)
    frozen_units = {int(row['slot']):row for row in load_table('verified-units.tsv')}
    frozen_fits = {(int(row['slot']),row['method']):row for row in load_table('verified-estimates-and-se.tsv')}
    q.require(len(frozen_units) == 32 and len(frozen_fits) == 64, 'frozen unit and fit keys are unique')
    cohorts, errors, failures, r_scenarios = defaultdict(list), {}, {}, {}
    verification = []
    original_contributions = {}
    for slot,(unit,y,predictors,model,slope) in enumerate(units):
        original = frozen_units.pop(slot)
        scenario = unit['scenario']
        gaussian = model == 1
        q.require(int(original['replicate']) == unit['replicate'] and int(original['n']) == len(y)
                  and original['family'] == ('Normal' if gaussian else 'Poisson')
                  and int(original['primitive_transitions']) == len(y)*(1+gaussian), 'frozen R cohort alignment')
        q.require(r_scenarios.setdefault(scenario,(original['scenario'],gaussian)) == (original['scenario'],gaussian),
                  'frozen R scenario membership differs')
        cohorts[scenario].append(unit['unit_index'])
        errors.setdefault(scenario, {'Full': [],'Restricted': []})
        failures.setdefault(scenario, {'Full': [],'Restricted': []})
        records = read_consumers(store,unit,y,predictors)
        seen_fits = {key for key,(result,_,_) in records.items()
                     if key[1:] == ('local','fit') or (result['value'] or {}).get('kind') == 'registered_regression_fit'}
        q.require(seen_fits == {('Full','local','fit'), ('Restricted','local','fit')}, 'unexpected A3 fit activity')
        for method in ('Full','Restricted'):
            expected, se, fit_commit, fit = verified_fit(records,method,'fit',y,gaussian,method=='Full')
            verify_projections(records,method,'fit','se',fit,fit_commit)
            _, point_commit, _ = records[(method,'output','point')]
            original_contributions[point_commit] = (unit['unit_index'], expected, float(slope))
            frozen = frozen_fits.pop((slot,method))
            q.require(frozen['scenario'] == original['scenario'] and frozen['replicate'] == original['replicate']
                      and frozen['observation_sha256'] == original['observation_sha256'], 'frozen fit attached to wrong observation')
            q.require((fit is not None) == (frozen['finite_MLE'] == 'TRUE'), 'frozen R finite-MLE status differs')
            failures[scenario][method].append(int(fit is None))
            if fit is not None:
                compare_components(expected, [float(frozen[k]) for k in ('intercept','slope')], 'frozen R fit')
                close(se,float(frozen['intercept_SE']), 'frozen R intercept SE')
                if method=='Full':
                    close(se,float(frozen['slope_SE']), 'frozen R slope SE')
                else:
                    q.require(not frozen['slope_SE'] and frozen['structural_slope_fixed'] == 'TRUE', 'frozen R fixed slope')
                errors[scenario][method].append([expected[0]-.5, expected[1]-float(slope)])
            verification.append({'slot':slot,'method':method,'fit_commit':fit_commit,'available':fit is not None})
    q.require(not frozen_units and not frozen_fits and len(set(r_scenarios.values())) == 8,
              'verified entire frozen R membership')
    commits = verify_commits(store,cohorts,64)
    for datum in commits.values():
        selected = datum['selection']
        unit_index, point, slope = original_contributions.pop(selected['operand_commit_identity'])
        q.require(unit_index == datum['unit_index'] and selected['operand_port'] == 'point'
                  and datum['contribution_role'] == 'ordered_coefficient_error', 'wrong A3 contribution source')
        outcome = datum['result']
        if point is None:
            q.require(outcome['status'] != 'Available' and outcome['value'] is None, 'undefined point contributed a value')
        else:
            q.require(outcome['status'] == 'Available' and outcome['value']['kind'] == 'vector',
                      'available A3 point omitted its ordered contribution')
            compare_components([q.bits(x) for x in outcome['value']['value_bits']],
                               [point[0]-.5,point[1]-slope], 'unit coefficient error')
    q.require(not original_contributions, 'every fitted point must have exactly one contribution')
    census = verify_report(desc,cohorts,errors,failures,r_scenarios,commits)
    rows.verify_chain(store)
    (out/'verified-fits.json').write_text(json.dumps(verification,indent=2)+'\n')
    (out/'verified-report-cells.json').write_text(json.dumps(census,indent=2)+'\n')
    return {'units':32,'attempts':32,'responses':960,'primitive_words':1440,
            'fit_tasks':len(verification),'available_fits':sum(v['available'] for v in verification),
            'contributions':len(commits),'report_cells':len(census),'independent_assertions':q.CHECKS,
            'scientific_replays':0,'independent_optimizer_calls':0}
