#!/usr/bin/env python3
"""Actual Linux subprocess custody acceptance for the read-only recovery inspector."""
from __future__ import annotations
import argparse,fcntl,hashlib,json,os,shutil,signal,subprocess,sys,time
from pathlib import Path
sys.path.insert(0,str(Path(__file__).resolve().parents[2] / "tools"))
from p6_m1_recovery_inspect import inspect, Refusal, identity

def need(ok,msg):
    if not ok:raise AssertionError(msg)

def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()

def inventory(root):
    return {str(p.relative_to(root)):(p.stat().st_ino,p.stat().st_size,sha(p))
            for p in root.rglob('*') if p.is_file()}

def refuse(**kw):
    try:inspect(**kw)
    except Refusal as e:return e.code
    raise AssertionError('expected refusal: '+str(kw))

def run(binary,source,root,label):
    return subprocess.run([str(binary),'run','--fresh',str(source),'--root',str(root),
                           '--occurrence',label],capture_output=True,text=True)

def main():
    p=argparse.ArgumentParser()
    p.add_argument('--engine',type=Path,required=True)
    p.add_argument('--evidence',type=Path,required=True)
    p.add_argument('--examples',type=Path,required=True)
    a=p.parse_args();engine=a.engine.resolve();evidence=a.evidence.resolve();examples=a.examples.resolve()
    evidence.mkdir(parents=True,exist_ok=False)
    base = '32c7f6adf9b29e0b00437b34c1cd5b53d7244e36'
    changed = subprocess.run(['git','diff','--name-only',base,'HEAD'],
        cwd=Path(__file__).resolve().parents[2],capture_output=True,text=True,check=True).stdout.splitlines() if os.environ.get('GITHUB_ACTIONS') == 'true' else None
    allowed = {'.github/workflows/p6-m1-recovery-inspection.yml',
               'planning/phase6/m1-recovery-inspection/CONTRACT.md',
               'qualification/p6-m1-recovery-inspection/test_recovery.py',
               'tools/p6_m1_recovery_inspect.py'}
    if changed is not None:
        need(set(changed)==allowed, f'unqualified source changes: {set(changed)^allowed}')
    (evidence/'SOURCE_SHA256.json').write_text(json.dumps({name:sha(Path(__file__).resolve().parents[2]/name)
        for name in sorted(allowed)},indent=2,sort_keys=True)+'\n')
    positive=evidence/'complete';positive.mkdir()
    source=positive/'SampleMeanDemo.sl';shutil.copyfile(examples/'SampleMeanDemo.sl',source)
    root=positive/'root';label='qualified-recovery-complete'
    native=run(engine,source,root,label)
    need(native.returncode==0,'fresh reference execution failed: '+native.stderr[:800])
    original=json.loads(native.stdout)
    kw={'source':source,'root':root,'engine':engine,'occurrence':label}
    saved=inventory(root)
    good=inspect(**kw)
    need(good['state']=='CompleteReportVerified'
         and good['scientific_units_closed']==4
         and good['committed_evaluations']==8
         and good['requested_aggregate_cells_projected']==2
         and good['recovered_task_invocations']==0
         and good['resume_authorized'] is False,'complete report custody contract differs')
    need(sha(next(root.rglob('REPORT-000001.json')))==good['original_report_byte_sha256'][0],
         'recovered report is not byte-identical to the original')
    need(original==json.loads(next(root.rglob('REPORT-000001.json')).read_text()),
         'original output and persisted report differ')
    need(saved==inventory(root),'read-only inspection modified the original store')
    wrong=refuse(**dict(kw,occurrence='foreign-occurrence'))
    need(wrong=='RECOVERY_OCCURRENCE','wrong occurrence not refused')
    # A copied or relocated root is not the original reserved device/inode.
    relocated=positive/'relocated';shutil.copytree(root,relocated)
    moved=refuse(**dict(kw,root=relocated))
    need(moved in ('RECOVERY_ROOT_STAMP','RECOVERY_ROOT_BINDING'),
         'relocated store received authority')
    # The original ROOT lock is the cooperative writer-exclusion boundary.
    lock=os.open(root/'ROOT.json',os.O_RDONLY)
    try:
        fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
        held=subprocess.run([sys.executable,str(Path(__file__).resolve().parents[2]/'tools/p6_m1_recovery_inspect.py'),
           '--source',str(source),'--root',str(root),'--engine',str(engine),
           '--occurrence',label],capture_output=True,text=True)
        need(held.returncode==4 and 'RECOVERY_LIVE_OWNER' in held.stderr,
             'live original owner lock not honored')
    finally:os.close(lock)
    need(inspect(**kw)['state']=='CompleteReportVerified','post-lock verification failed')
    # Source drift is refused even when it is restored afterward.
    original_source=source.read_bytes();source.write_bytes(original_source.replace(b'mean(X)',b'mean(X)+1'))
    drift=refuse(**kw);source.write_bytes(original_source)
    need(drift=='RECOVERY_SOURCE_BINDING','altered source was admitted')
    # Content-addressed file corruption must be detected, including a
    # correctly serialized but source-incompatible *rehash* of the last report.
    report=next(root.rglob('REPORT-000001.json'));report_original=report.read_bytes()
    modified=bytearray(report_original);modified[-12] ^= 1; report.write_bytes(modified)
    damaged=refuse(**kw);report.write_bytes(report_original)
    need(damaged in ('RECOVERY_JSON','RECOVERY_RECORD_HASH'), 'modified report not detected')
    record=json.loads(report_original)
    record['descriptor']['tables'][0]['rows'][0]['cells'][0]['value']['display']='false-value'
    record['identity']=identity('simlang/evaluation/ScientificReport/v1',record['descriptor'])
    report.write_text(json.dumps(record,separators=(',',':'),ensure_ascii=False))
    forged=refuse(**kw);report.write_bytes(report_original)
    need(forged=='RECOVERY_REPORT_PROJECTION',
         'independent snapshot projection missed rehashed forged report')
    need(saved==inventory(root),'positive root changed after restored fault controls')
    # Real process interruption: kill the 8-unit program after the first
    # complete unit and the next generator's original durable BEGIN.
    interrupted=evidence/'interrupted';interrupted.mkdir()
    second_source=interrupted/'NormalLocationAndVariance.sl'
    shutil.copyfile(examples/'NormalLocationAndVariance.sl',second_source)
    second_root=interrupted/'root';second_label='qualified-interrupted-owner'
    cmd=[str(engine),'run','--fresh',str(second_source),'--root',str(second_root),
         '--occurrence',second_label]
    proc=subprocess.Popen(cmd,stdout=subprocess.PIPE,stderr=subprocess.PIPE)
    witness=second_root/'results/m1-normal-location-variance/UNIT-000002-BEGIN.json'
    started=time.monotonic()
    try:
        while not witness.is_file():
            need(time.monotonic()-started<40,'interrupted process did not reach durable second BEGIN')
            need(proc.poll() is None,'execution completed before interrupt point')
            time.sleep(.006)
        proc.kill();proc.communicate(timeout=5)
    finally:
        if proc.poll() is None:proc.kill();proc.communicate()
    need(proc.returncode in (-signal.SIGKILL,128+signal.SIGKILL),'actual process kill not observed')
    before=inventory(second_root)
    partial=inspect(source=second_source,root=second_root,engine=engine,occurrence=second_label)
    need(partial['state'] in ('InterruptedAttemptInspectionOnly','IncompleteOriginalRosterInspectionOnly')
         and partial['committed_generators']>=1
         and partial['scientific_units_closed']==0
         and partial['report_versions_verified']==0
         and partial['recovered_task_invocations']==0
         and partial['resume_authorized'] is False,'interrupted study incorrectly handled')
    need(before==inventory(second_root),'inspection modified interrupted original evidence')
    # Repeated assessment is pure/read-only; no task replay or change of tip.
    replay=inspect(source=second_source,root=second_root,engine=engine,occurrence=second_label)
    need(replay==partial and before==inventory(second_root),'read-only history replay not idempotent')
    status={
      'schema':'SimLang-M1RecoveryInspectionQualification-v1',
      'status':'PASS',
      'complete_report':good,
      'interrupted_original':partial,
      'negative_controls':{
          'wrong_occurrence':wrong,'relocated_root':moved,
          'locked_live_owner':'RECOVERY_LIVE_OWNER',
          'source_drift':drift,'corrupt_bytes':damaged,
          'rehashed_report_projection':forged},
      'original_store_contents_preserved':True,
      'actual_interrupted_process_exit':proc.returncode,
      'scientific_work_performed_by_recovery':0,
      'resumed_executions':0,
      'writable_resume_authorized':False,
    }
    (evidence/'QUALIFICATION.json').write_text(json.dumps(status,indent=2,sort_keys=True)+'\n')
    print('PASS read-only original-bound completed report and actual interruption;',
          'dispatched recovery tasks 0; writable resume withheld')

if __name__=='__main__':main()
