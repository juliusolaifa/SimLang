"""Run one registered original native occurrence, or verify its retained evidence."""
import argparse
import hashlib
import importlib
import json
import os
from pathlib import Path
import select
import shutil
import signal
import subprocess
import sys
import time

import host_preflight as host

HERE = Path(__file__).resolve().parent
WORKSPACE = HERE.parents[1]
LABELS = {'A3': ('m1-s3d4e-original-a3', 'results/a3-regression-and-count'),
          'A4': ('m1-s3d4e-original-a4', 'results/a4-statistical-inference')}
BOUNDED_ENV = {'PATH':'/simlang-no-host-runtimes', 'LC_ALL':'C'}


def write_json(path, value):
    path.write_text(json.dumps(value,indent=2)+'\n')


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def native_args(caps, args):
    return ['/usr/bin/prlimit', '--as='+str(caps['per_process_address_space_safety_cap_bytes']), '--', *args]


def outputs(out, label, command, seconds, caps, env=BOUNDED_ENV):
    started = time.monotonic()
    with (out/(label+'.stdout')).open('wb') as stdout, (out/(label+'.stderr')).open('wb') as stderr:
        process = subprocess.Popen(['/usr/bin/time','-v','-o',out/(label+'.time'),*native_args(caps, command)],
                                   stdout=stdout,stderr=stderr,env=env,start_new_session=True)
        try:
            deadline = started + seconds
            while process.poll() is None:
                require(time.monotonic() < deadline, f'{label} reached its registered deadline')
                require(shutil.disk_usage(out).free >= 1024**3, 'less than 1 GiB emergency evidence headroom')
                auxiliary_bytes = sum(p.stat().st_size for p in out.iterdir() if p.is_file())
                require(auxiliary_bytes <= caps['additional_local_evidence_bytes'], 'ancillary evidence cap exceeded')
                try:
                    process.wait(timeout=min(1,max(.001,deadline-time.monotonic())))
                except subprocess.TimeoutExpired:
                    pass
        finally:
            if process.poll() is None:
                os.killpg(process.pid,signal.SIGKILL)
                process.wait(timeout=10)
    wall = time.monotonic()-started
    (out/(label+'.exit')).write_text(str(process.returncode)+'\n')
    usage = (out/(label+'.time')).read_text()
    peak = next(int(line.split()[-1]) for line in usage.splitlines() if 'Maximum resident set size' in line)
    require(peak*1024 <= caps['per_process_peak_rss_bytes'], f'{label} exceeded RSS ceiling')
    require(process.returncode == 0, f'{label} failed exit {process.returncode}')
    return {'wall_seconds':wall,'peak_rss_kib':peak}


def interrupt_once(out, caps, driver, source, root, label, seconds):
    started = time.monotonic()
    with (out/'producer.stderr').open('wb') as stderr:
        pending = subprocess.Popen(native_args(caps, [driver,source,root,label,'producer']),
                                   stdout=subprocess.PIPE,stderr=stderr,env=BOUNDED_ENV)
        try:
            ready = select.select([pending.stdout],[],[],min(seconds,120))[0]
            response = pending.stdout.readline() if ready else b''
            (out/'producer.stdout').write_bytes(response)
            require(response == b'DURABLE producer\n', 'original did not reach the registered producer cut')
            reconciled = sorted(root.rglob('UNIT-*-RECONCILIATION.json'))
            require(len(reconciled) == 1, 'need exactly one reconciled original unit at the SIGKILL cut')
            status = Path(f'/proc/{pending.pid}/status').read_text()
            peak = next(int(line.split()[1]) for line in status.splitlines() if line.startswith('VmHWM:'))
            pending.send_signal(signal.SIGKILL)
            require(pending.wait(timeout=10) == -signal.SIGKILL, 'actual original Linux process loss not established')
            require(peak*1024 <= caps['per_process_peak_rss_bytes'], 'producer exceeded RSS ceiling')
        finally:
            if pending.poll() is None:
                pending.kill()
                pending.wait(timeout=10)
    return {'wall_seconds':time.monotonic()-started,'peak_rss_kib':peak,'signal':'SIGKILL','resolved_units':1}


def verify_reference(study, manifest):
    reference = HERE / 'reference' / study
    parent = (reference/'EVIDENCE_SOURCE.txt').read_text().splitlines()[0]
    require(parent == manifest['frozen_reference_archive_sha256']+'  '+manifest['frozen_reference_archive'],
            'wrong archived reference lineage')
    for line in (reference/'SHA256SUMS').read_text().splitlines():
        digest,name = line.split()
        require(host.sha256(reference/name) == digest, f'frozen reference evidence bytes differ: {name}')


def preflight(study, binary, driver, out, registration, settings):
    host.verify_host(WORKSPACE,out)
    runner = json.loads((out/'host.json').read_text())
    require({entry['fstype'] for entry in runner['filesystem']['filesystems']} == {'ext4'}, 'registered ext4 required')
    host.smoke(out)
    verify_reference(study,settings)
    version = host.command(str(binary),'--version').strip()
    require(version == registration['observed_preflight']['build']['version'], 'native version identity mismatch')
    compiler = host.command('rustc','-vV').strip()
    require(compiler == registration['observed_preflight']['build']['compiler'], 'native compiler identity mismatch')
    write_json(out/'runtime-build.json',{'version':version,'compiler':compiler,'binary_sha256':host.sha256(binary),
                                         'driver_sha256':host.sha256(driver)})
    source = WORKSPACE/settings['source']
    require(host.sha256(source) == settings['source_raw_sha256'], 'frozen source bytes changed')
    plan_text = host.command(str(binary),'plan',str(source))
    (out/'native-plan.json').write_text(plan_text)
    plan = json.loads(plan_text)
    require(host.sha256(out/'native-plan.json') == settings['nondispatch_plan_sha256'], 'full source-bound registered plan bytes differ')
    require({key:item['sha256'] for key,item in plan['identities'].items()} == settings['verified_inspection_identities'],
            'source, scientific plan, execution or report request identity mismatch')
    require(not plan['dispatch_authorized'] and not plan['scientific_work_started']
            and not plan['store_accessed'] and plan['randomization_words_consumed'] == 0, 'predispatch opened a store')
    resource_path = out/'new-store'
    label, _ = LABELS[study]
    resources = json.loads(host.command(str(driver),str(source),str(resource_path),label,'admission'))
    write_json(out/'native-resource-admission.json',resources)
    bounds = settings['logical_admission']
    caps = registration['enforced_caps']
    require(not resource_path.exists() and not resources['physical_resource_reservation']
            and resources['complete_retained_records'] == bounds['retained_records']
            and resources['complete_history_byte_upper_bound'] == bounds['historical_bytes_upper_bound']
            and resources['producer_resource_plan']['max_history_bytes'] == caps['per_occurrence_native_logical_history_bytes']
            and resources['descriptor_admission']['required_open_descriptors'] <= bounds['conservative_descriptor_demand'],
            'native resource admission differs from the registration')
    require(shutil.disk_usage(out).free >= caps['minimum_postbuild_preoccurrence_disk_free_bytes'],
            'postbuild and temporary storage exceed physical admission')
    return source, plan


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--study',choices=LABELS,required=True)
    parser.add_argument('--verify-retained',action='store_true')
    for name in ('binary','driver','evidence'):
        parser.add_argument('--'+name,type=Path,required=True)
    args = parser.parse_args()
    out,binary,driver = (p.resolve() for p in (args.evidence,args.binary,args.driver))
    registration = json.loads((HERE/'WORKLOAD_RUNNER_REGISTRATION.json').read_text())
    settings = registration['studies'][args.study]
    caps = registration['enforced_caps']
    label, relative_store = LABELS[args.study]
    root = out/'new-store'
    verifier = importlib.import_module('verify_'+args.study.lower())
    source = WORKSPACE/settings['source']
    if args.verify_retained:
        verify_reference(args.study,settings)
        plan = json.loads((out/'native-plan.json').read_text())
        recovered_resources = {}
        started = time.monotonic()
    else:
        require(os.environ.get('GITHUB_RUN_ATTEMPT') == '1' and os.environ.get('GITHUB_ACTIONS') == 'true',
                'unregistered Linux execution or workflow rerun')
        source,plan = preflight(args.study,binary,driver,out,registration,settings)
        started = time.monotonic()
        root.mkdir(mode=0o700)
        producer = interrupt_once(out,caps,driver,source,root,label,caps['scientific_dispatch_cutoff_seconds'])
        write_json(out/'producer-measurement.json',producer)
        prefix = verifier.q.inventory(root)
        write_json(out/'pre-recovery-prefix.json',prefix)
        dispatch_seconds = caps['scientific_dispatch_cutoff_seconds']-(time.monotonic()-started)
        require(dispatch_seconds > 0, 'scientific dispatch cutoff reached at durable cut')
        recovered_resources = outputs(out,'native-recovery', [binary,'run','--recover',source,'--root',root,
                                       '--occurrence',label], dispatch_seconds,caps)
    store = root/relative_store
    final = verifier.q.inventory(root)
    prefix = json.loads((out/'pre-recovery-prefix.json').read_text())
    require(bool(prefix) and all(final.get(path) == identity for path,identity in prefix.items()),
            'durable original prefix bytes or inode changed')
    candidates = sorted(store.glob('REPORT-*.json'))
    require(len(candidates) == 1, 'expected exactly one immutable original report')
    report = candidates[0].read_bytes()
    require(report+b'\n' == (out/'native-recovery.stdout').read_bytes(), 'public report differs from stored report')
    desc = json.loads(report,object_pairs_hook=verifier.unique_fields)['descriptor']
    require(desc['scientific_units_completed'] == settings['scientific_counters']['units']
            and desc['evaluation_tasks_completed'] == settings['scientific_counters']['contributions'],
            'original scientific or evaluation closure incomplete')
    accounting = verifier.verify(store,plan,desc,out)
    remaining = caps['per_study_scientific_run_and_verification_wall_seconds']-(time.monotonic()-started)
    require(remaining > 0, 'no time remains for independent native report custody')
    inspection_resources = outputs(out,'report-inspection',
        [sys.executable,'-B',WORKSPACE/'tools/p6_m1_recovery_inspect.py','--source',source,'--root',root,
         '--engine',binary,'--occurrence',label],remaining,caps)
    inspection = json.loads((out/'report-inspection.stdout').read_text())
    require(inspection['state']=='CompleteReportVerified' and inspection['scientific_dispatch_by_recovery']==0
            and inspection['requested_aggregate_cells_projected']==settings['scientific_counters']['report_cells']
            and inspection['original_report_byte_sha256']==[hashlib.sha256(report).hexdigest()],
            'independent authenticated native report inspection failed')
    finished = time.monotonic()-started
    require(finished <= caps['per_study_scientific_run_and_verification_wall_seconds'], 'registered total cap exceeded')
    disk_files = [p.stat() for p in root.rglob('*') if p.is_file()]
    require(sum(st.st_size for st in disk_files) <= caps['per_occurrence_native_logical_history_bytes'], 'logical history cap exceeded')
    report_path = out/'verified-native-report.json'
    report_path.write_bytes(report)
    write_json(out/'original-accounting.json',accounting | {'status':'PASS','report_sha256':host.sha256(report_path),
               'wall_seconds':finished,'recovered_resources':recovered_resources,'report_inspection_resources':inspection_resources,
               'persistent_files':len(disk_files),'logical_storage_bytes':sum(s.st_size for s in disk_files),
               'allocated_storage_bytes':sum(s.st_blocks*512 for s in disk_files),'maximum_file_bytes':max(s.st_size for s in disk_files),
               'prefix_files':len(prefix),'qualification_only':args.verify_retained})
    print(f"S3D4E {args.study} PASS {accounting['independent_assertions']} independent assertions. "
          f"{accounting['units']} completed original units and {accounting['report_cells']} verified cells.")


if __name__ == '__main__':
    main()
