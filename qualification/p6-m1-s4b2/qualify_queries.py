"""Check native scalar atom operations against independent rational references."""
import argparse
from fractions import Fraction
import json
from pathlib import Path
import subprocess
import sys

from qualify_atoms import q, rows, HERE


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    for field in ('binary','evidence'):
        parser.add_argument('--'+field,type=Path,required=True)
    args=parser.parse_args()
    binary,out=args.binary.resolve(),args.evidence.resolve()
    out.mkdir()
    source=HERE/'AtomLawQueries.sl'
    baseline=source.read_text()
    for name,before,after,code in (
        ('wrong-law','mass(P, -1.25)','mass(Normal(0, 1), -1.25)','LAW_QUERY_PROFILE'),
        ('wrong-threshold','mass(P, -1.25)','mass(P, true)','LAW_QUERY_PROFILE'),
        ('endpoint-quantile','quantile(P, 0.5)','quantile(P, 1)','QUANTILE_PROFILE'),
        ('invalid-constructor','Bernoulli(0.25)','Bernoulli(1.01)','LAW_PARAMETER_DOMAIN'),
        ('invalid-shape','PointMass(-1.25)','PointMass(X)','LAW_PARAMETER_TYPE'),
    ):
        control=out/f'{name}.sl'
        control.write_text(baseline.replace(before,after,1))
        failed=q.cli(binary,out,'check',str(control),name=name)
        q.require(failed.returncode != 0 and not failed.stdout and json.loads(failed.stderr)['code']==code,
                  'typed query refusal '+name)
    root=out/'root'
    run=q.cli(binary,out,'run','--fresh',str(source),'--root',str(root),'--occurrence','s4b2-atom-queries',name='queries')
    q.require(run.returncode==0 and not run.stderr,f'native queries run refused: {run.stderr!r}')
    store=root/'results/atom-queries'
    report,=store.glob('REPORT-*.json')
    q.require(report.read_bytes()+b'\n'==run.stdout,'public report matches immutable record')
    observed=rows.read(report)
    a,p=Fraction(-5,4),Fraction(1,4)
    expected={'PointMassValue':1,'PointOutside':0,'PointCDF':1,'PointQuantile':a,'PointMean':a,'PointVariance':0,
              'BernoulliMass':1-p,'BernoulliOutside':0,'BernoulliCDF':1-p,'BernoulliTie':0,'BernoulliAbove':1,
              'BernoulliMean':p,'BernoulliVariance':p*(1-p)}
    for table in observed['tables']:
        for row in table['rows']:
            for cell in row['cells']:
                name=cell['evaluation_name']
                q.require(cell['status']=='Available' and cell['denominator']==2
                          and q.bits(cell['value']['bits'])==float(expected.pop(name)),f'exact rational oracle for {name}')
    q.require(not expected and observed['scientific_units_completed']==2
              and observed['evaluation_tasks_completed']==26,'all native query reports covered')
    packets=0
    for path in store.glob('UNIT-??????-CANDIDATE.json'):
        candidate=rows.read(path)
        packet=candidate['primitive_packet']['descriptor']
        q.require(packet['steps']==packet['budget']==packet['offset_end']==0
                  and packet['start']==packet['end'] and not packet['numerators'], 'no words used by deterministic source')
        packets+=1
    q.require(packets==2,'one deterministic source producer per unit')
    for path in store.glob('UNIT-*-CONSUMER-*-CANDIDATE.json'):
        consumer=rows.read(path)
        q.require(consumer['primitive_words_consumed']==0,'law construction, query and consumer use zero primitive words')
    before=q.inventory(root)
    recovered=q.cli(binary,out,'run','--recover',str(source),'--root',str(root),'--occurrence','s4b2-atom-queries',name='recovered')
    after=q.inventory(root)
    appended=[Path(path).name for path in after.keys()-before.keys()]
    q.require(recovered.returncode==0 and not recovered.stderr and recovered.stdout==run.stdout
              and all(after.get(path)==entry for path,entry in before.items())
              and len(appended)==2 and all(name.startswith('RECOVERY-') for name in appended),
              'same-build recovery preserves original immutable bytes and appends only custody intent and commit')
    commit,=store.glob('RECOVERY-*-COMMIT.json')
    custody=rows.read(commit)
    q.require(custody['status']=='OriginalCustodyReacquired'
              and custody['scientific_attempts']==custody['primitive_words_consumed']==0,
              'no scientific replay during completed report recovery')
    inspector=HERE.parents[1]/'tools/p6_m1_recovery_inspect.py'
    checked=subprocess.run([sys.executable,'-B',inspector,'--source',source,'--root',root,'--engine',binary,'--occurrence','s4b2-atom-queries'],
                           capture_output=True,text=True,timeout=45,check=False)
    (out/'report-inspection.stdout').write_text(checked.stdout)
    (out/'report-inspection.stderr').write_text(checked.stderr)
    q.require(checked.returncode==0 and not checked.stderr,f'independent native report custody: {checked.stderr}')
    result=json.loads(checked.stdout)
    q.require(result['state']=='CompleteReportVerified' and result['scientific_dispatch_by_recovery']==0
              and result['requested_aggregate_cells_projected']==13,'whole registered law query report')
    rows.verify_chain(store)
    (out/'accounting.json').write_text(json.dumps({'status':'PASS','independent_assertions':q.CHECKS,
          'deterministic_units':2,'primitive_words':0,'report_cells':13,'contributions':26,
          'scientific_replays':0,'report_sha256':q.sha(report.read_bytes())},indent=2)+'\n')
    print(f'S4B2C1 atom query PASS: {q.CHECKS} independent assertions; 13 cells, zero RNG words, zero replays')


if __name__=='__main__':
    main()
