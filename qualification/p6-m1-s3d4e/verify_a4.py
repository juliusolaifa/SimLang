"""Verify every original A4 inference, scientific contribution and report cell."""
import csv
from collections import defaultdict
from fractions import Fraction
import importlib.util
import json
import math
from pathlib import Path
import statistics

from registered_rows import verify_registered_rows
import verify_a3 as common

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location('inferential_metrics', HERE.parent / 'p6-m1-s3d4d/qualify.py')
metrics = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(metrics)
inference = metrics.inference
q, rows = common.q, common.rows
unique_fields = common.unique_fields


def load_table(name):
    with (HERE/'reference/A4'/name).open(newline='') as source:
        return list(csv.DictReader(source,delimiter='\t'))


def certified_lr(left,right):
    """Enclose 2(sum)*sum d^(2k)/((2k)(2k-1)) using a geometric tail."""
    total = left+right
    d = Fraction(left-right,total)
    d2 = d*d
    deviance = 2*total*sum(d2**k/Fraction((2*k)*(2*k-1)) for k in range(1,33))
    tail = 2*total*d2**33/(66*65*(1-d2))
    cutoff_lo,cutoff_hi = Fraction('3.84145882069410'),Fraction('3.84145882069415')
    if deviance > cutoff_hi:
        return True
    if deviance+tail < cutoff_lo:
        return False
    return None


def calculations(y, point, se, gaussian):
    z = point[1]/se
    normal = math.erfc(abs(z)/math.sqrt(2))
    limits = {'wald': 1.959963984540054}
    probabilities = {'wald':normal}
    decisions = {'wald':normal < .05}
    if gaussian:
        student = inference.student(z,len(y)-2)
        probabilities['student'] = student
        decisions['student'] = student < .05
        limits['student'] = inference.quantile(len(y)-2)
    else:
        left,right = int(math.fsum(y[:len(y)//2])),int(math.fsum(y[len(y)//2:]))
        midpoint = (left+right)/2
        deviance = 2*(left*math.log(left/midpoint)+right*math.log(right/midpoint))
        probabilities['lr'] = math.erfc(math.sqrt(deviance/2))
        decisions['lr'] = certified_lr(left,right)
    outputs = {method+'_probability':p for method,p in probabilities.items()}
    outputs.update({method+'_decision':decision for method,decision in decisions.items()})
    outputs.update({method+'_interval':(point[1]-critical*se,point[1]+critical*se)
                    for method,critical in limits.items()})
    return outputs


def check_unit(store,unit,y,predictors,gaussian,slope,frozen_ports):
    owner = 'Inference'
    records = common.read_consumers(store,unit,y,predictors)
    point,se,full_commit,fit = common.verified_fit(records,owner,'full',y,gaussian,True)
    q.require(fit is not None, 'original prequalified A4 full fit failed scientific admission')
    common.verify_projections(records,owner,'full','model_se',fit,full_commit)
    fit_names = {key[2] for key,(r,_,_) in records.items()
                 if key[:2] == (owner,'local') and (r['value'] or {}).get('kind') == 'registered_regression_fit'}
    q.require(fit_names == ({'full'} if gaussian else {'full','restricted'}), 'inactive or repeated A4 fit')
    for name,expected in (('df',len(y)-2),('beta',point[1]),('se_beta',se)):
        result,_,proofs = records[(owner,'local',name)]
        q.require(proofs['full']['provenance']['identity'] == full_commit, 'statistical inference used a different fit')
        common.close(q.bits(result['value']['bits']),expected,name)
    if not gaussian:
        _,_,restricted_commit,restricted = common.verified_fit(records,owner,'restricted',y,False,False)
        q.require(restricted is not None and restricted_commit != full_commit, 'LR needs two distinct admitted fits')
        full_inputs = records[(owner,'local','full')][2]
        restricted_inputs = records[(owner,'local','restricted')][2]
        q.require({n:p['provenance']['identity'] for n,p in full_inputs.items()}
                  == {n:p['provenance']['identity'] for n,p in restricted_inputs.items()}, 'LR fits lack shared authenticated operands')
        for kind,name in [('local','lr'),('output','lr_decision')]:
            inputs = records[(owner,kind,name)][2]
            q.require(inputs['full']['provenance']['identity'] == full_commit
                      and inputs['restricted']['provenance']['identity'] == restricted_commit
                      and inputs['y']['provenance']['identity'] == full_inputs['y']['provenance']['identity'],
                      'LR calculation or decision used a different fit or response')
    expected = calculations(y,point,se,gaussian)
    active = {key[2] for key in records if key[:2] == (owner,'output')}
    q.require(len(frozen_ports)==10 and active=={name for name, item in frozen_ports.items() if item['status']=='Admitted'}
              and active=={'point','model_se'} | set(expected), 'active native ports differ from source and R reference')
    outcomes,contributions = {},{}
    for name,value in expected.items():
        result,commit,inputs = records[(owner,'output',name)]
        field = name.rsplit('_',1)[1]
        identity = inputs['@target_identity']['provenance']
        target = 'slope' if field=='interval' else 'null_slope'
        q.require(identity['name']==target and not identity['numerical_truth_access'], 'wrong target or information grant')
        q.require(result['status']=='Available' and value is not None, 'unexpected inference status in frozen A4')
        datum = result['value']
        method = name.split('_',1)[0]
        metrics_for_method = outcomes.setdefault(method,{})
        if field=='decision':
            q.require(datum['kind']=='boolean' and datum['value'] is value, 'test decision differs')
            metrics_for_method['reject'] = float(value)
            metrics_for_method['failure'] = 0.0
            contributions[commit] = (unit['unit_index'],name,[float(value)])
        elif field=='interval':
            q.require(datum['kind']=='interval' and datum['closed'], 'confidence set is not a closed interval')
            common.compare_components([q.bits(datum[k]) for k in ('lower_bits','upper_bits')],value,name)
            coverage = float(value[0]<=slope<=value[1])
            length = value[1]-value[0]
            metrics_for_method.update({'interval_failure':0.0,'coverage':coverage,'length':length})
            contributions[commit] = (unit['unit_index'],name,[coverage,length])
        else:
            inference.comparable(q.bits(datum['bits']),value,name)
    return outcomes,contributions,{'active_ports':sorted(active),'fits':len(fit_names),
                                   'tests':sum(name.endswith('_decision') for name in expected),
                                   'intervals':sum(name.endswith('_interval') for name in expected)}


def cell_value(cell,status,denominator,value,label):
    q.require(cell['status']==status and cell['denominator']==denominator, f'{label}: wrong native status or denominator')
    if value is None:
        q.require(cell['value'] is None, f'{label}: absent value field contains a scientific value')
    else:
        inference.comparable(q.bits(cell['value']['bits']),value,label)


def verify_report(desc,cohorts,tables,reference_scenarios,commits):
    r_cells = {(item['scenario'],item['metric']):item for item in load_table('final-report-parity.tsv')}
    q.require(len(r_cells)==352,'frozen A4 report has 352 unique cells')
    census=[]
    names = set(metrics.POINTS)|set(metrics.PAIRS)
    for row in desc['tables'][0]['rows']:
        scenario=row['scenario']
        r_scenario,gaussian,slope=reference_scenarios[scenario]
        values={}
        members=tables[scenario]
        q.require(len(members)==4, 'original A4 report cohort needs exactly four units')
        cells={c['evaluation_name']:c for c in row['cells']}
        q.require(set(cells)==names|{name+'MCSE' for name in names} and len(row['cells'])==44,
                  'all source requests exactly once')
        for name,(method,operation) in metrics.POINTS.items():
            active = method!='lr' if gaussian else method!='student'
            stratified = operation in ('size','power')
            eligible = active and (not stratified or (slope==0)==(operation=='size'))
            point = [item[method]['reject' if stratified else operation] for item in members] if eligible else None
            cell=cells[name]
            disposition = 'Eligible' if eligible else ('HypothesisStratumExcluded' if active else 'NotApplicableFamily')
            q.require(cell['known_eligible']==4*eligible and cell['known_ineligible']==4*(not eligible)
                      and cell['unknown_eligibility']==0 and cell['inference_eligibility']==disposition
                      and cell['hypothesis_truth'] is ((slope==0) if active and stratified else None),
                      'A4 eligible population or scientific hypothesis differs')
            if not eligible:
                cell_value(cell,'EmptyEligibleCohort',None,None,name)
            elif not gaussian and stratified:
                cell_value(cell,'Withheld',None,None,name)
                q.require(cell['reason']=='unconditional_inference_not_total' and cell['descriptive_denominator']==4,
                          'unsupported primary finite-sample Poisson calibration was admitted')
                inference.comparable(q.bits(cell['descriptive_complete_cohort_rate']['bits']), statistics.mean(point),name)
                point=None
            else:
                cell_value(cell,'Available',4,statistics.mean(point),name)
            values[name]=point
        for name,(left,right) in metrics.PAIRS.items():
            sides=(values[left],values[right])
            point=[a-b for a,b in zip(*sides,strict=True)] if all(side is not None for side in sides) else None
            values[name]=point
            cell_value(cells[name],'Available' if point is not None else 'EmptyEligibleCohort',
                       4 if point is not None else None, statistics.mean(point) if point is not None else None,name)
        for name,point in values.items():
            cell=cells[name+'MCSE']
            available=gaussian and point is not None
            cell_value(cell,'ModelBasedMCSEAvailable' if available else 'Withheld',4 if available else None,
                       statistics.stdev(point)/2 if available else None,name+' MCSE')
            uncertainty=cell['uncertainty']
            model=uncertainty['model']
            q.require((not available and model is None) or (available and model is not None
                      and model['profile']=='registered_fixed_iid_gaussian_regression' and model['target']==cell['target']),
                      'unsupported uncertainty admitted or target identity changed')
            q.require(not uncertainty['population_zero_variance_established'], 'empirical zero variation was promoted')
        for name,cell in cells.items():
            common.check_links(cell,commits,cohorts[scenario])
            frozen=r_cells.pop((r_scenario,name))
            q.require(cell['status']==frozen['status'] and cell['denominator']==(int(frozen['denominator']) if frozen['denominator'] else None),
                      'frozen R status or denominator disagrees')
            if frozen['value']:
                actual=q.bits(cell['value']['bits'])
                inference.comparable(actual,float(frozen['value']),name+' frozen R')
                inference.comparable(actual,float(frozen['reference']),name+' frozen independent')
            else:
                q.require(cell['value'] is None, 'frozen withheld report has acquired a point value')
            if frozen['descriptive_rate']:
                inference.comparable(q.bits(cell['descriptive_complete_cohort_rate']['bits']),float(frozen['descriptive_rate']),name+' R descriptive')
            census.append({'scenario':scenario,'request':name,'status':cell['status']})
    q.require(not r_cells and len(census)==352, 'not all original A4 report cells verified')
    return census


def verify(store,plan,desc,out):
    units=verify_registered_rows(q,rows,store,plan,20260404)
    r_observations=defaultdict(list)
    for row in load_table('verified-observations.tsv'):
        r_observations[int(row['slot'])].append(row)
    r_ports=defaultdict(dict)
    for row in load_table('verified-ports.tsv'):
        r_ports[int(row['slot'])][row['port']]=row
    q.require(len(r_observations)==len(r_ports)==32,'complete frozen R cohort')
    cohorts,tables,reference_scenarios=defaultdict(list),defaultdict(list),{}
    contributions,outcomes={},[]
    for slot,(unit,y,x,model,slope) in enumerate(units):
        gaussian=model==1
        scenario=unit['scenario']
        original=r_observations.pop(slot)
        for index,(response,predictor,item) in enumerate(zip(y,x,original,strict=True),1):
            q.require(item['scenario']==original[0]['scenario'] and int(item['replicate'])==unit['replicate']
                      and int(item['row'])==index and float(item['x'])==predictor
                      and item['family']==('Normal' if gaussian else 'Poisson'), 'frozen observation record order differs')
            center=.5+float(slope)*predictor
            common.close(float(item['eta']),center,'frozen linear predictor')
            common.close(float(item['parameter']),center if gaussian else math.exp(center),'frozen row law')
            for key in ('response','reference'):
                q.require(rows.compare([response],[float(item[key])],model),'original observed response differs from R')
        mapped=(original[0]['scenario'],gaussian,float(slope))
        q.require(reference_scenarios.setdefault(scenario,mapped)==mapped, 'R scientific scenario mapping disagrees')
        cohorts[scenario].append(unit['unit_index'])
        results, expected, counts=check_unit(store,unit,y,x,gaussian,float(slope),r_ports.pop(slot))
        tables[scenario].append(results)
        q.require(not (set(contributions)&set(expected)), 'duplicated inference output custody')
        contributions.update(expected)
        outcomes.append(counts)
    q.require(not r_observations and not r_ports and len(set(reference_scenarios.values()))==8,
              'did not align all R cohort memberships')
    commits=common.verify_commits(store,cohorts,112)
    for datum in commits.values():
        selected=datum['selection']
        unit,port,expected=contributions.pop(selected['operand_commit_identity'])
        q.require(unit==datum['unit_index'] and port==selected['operand_port'] and datum['eligibility']=='Eligible',
                  'committed inference contribution used wrong output or cohort')
        value=datum['result']['value']
        actual=[q.bits(value['bits'])] if value['kind']=='scalar' else [q.bits(x) for x in value['value_bits']]
        common.compare_components(actual,expected,'independent original inferential contribution')
    q.require(not contributions, 'did not consume all expected inference contributions')
    census=verify_report(desc,cohorts,tables,reference_scenarios,commits)
    rows.verify_chain(store)
    counts={key:sum(item[key] for item in outcomes) for key in ('fits','tests','intervals')}
    q.require(counts=={'fits':48,'tests':64,'intervals':48}, 'active original scientific workload counts differ')
    (out/'verified-inference.json').write_text(json.dumps(outcomes,indent=2)+'\n')
    (out/'verified-report-cells.json').write_text(json.dumps(census,indent=2)+'\n')
    return counts|{'units':32,'attempts':32,'responses':960,'primitive_words':1440,'contributions':112,
                  'report_cells':352,'independent_assertions':q.CHECKS,'scientific_replays':0,
                  'independent_optimizer_calls':0}
