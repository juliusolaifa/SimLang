#!/usr/bin/env python3
"""Build the exact committed package and run its focused native qualification."""
from pathlib import Path, PurePosixPath
import argparse, hashlib, io, os, re, shutil, subprocess, tarfile, tempfile
ROOT=Path(__file__).resolve().parents[1]
def require(ok,msg):
    if not ok: raise SystemExit('FAIL: '+msg)
def git(*a): return subprocess.check_output(['git','-C',str(ROOT),*a])
def sha(p): return hashlib.sha256(p.read_bytes()).hexdigest()
def verify(p):
    m=p/'inst/provenance/integrated-source.sha256'; seen=set()
    for line in m.read_text(encoding='utf-8').splitlines():
        h,n=line.split('  ',1); q=p/n
        require(n not in seen and q.is_file() and p.resolve() in q.resolve().parents,'invalid manifest path '+n)
        require(sha(q)==h,'source hash mismatch '+n); seen.add(n)
    require(sha(m)==(m.parent/'manifest.sha256').read_text().strip(),'manifest fingerprint')
    r={x.relative_to(p).as_posix() for x in (p/'R').glob('*.R')}
    require(r <= seen,'unregistered R source')
    return len(seen),len(r),sha(m)
def checkout(dst):
    with tarfile.open(fileobj=io.BytesIO(git('archive','--format=tar','HEAD'))) as t:
        for m in t.getmembers():
            n=PurePosixPath(m.name); require(not n.is_absolute() and '..' not in n.parts,'unsafe archive path')
            p=dst/m.name
            if m.isdir(): p.mkdir(parents=True,exist_ok=True)
            elif m.isfile(): p.parent.mkdir(parents=True,exist_ok=True); p.write_bytes(t.extractfile(m).read())
            else: require(False,'nonregular tracked path '+m.name)
def main():
    ap=argparse.ArgumentParser();ap.add_argument('--verify-only',action='store_true');ap.add_argument('--profile-only',action='store_true',help='diagnostic only; not qualification');ap.add_argument('--evidence-dir',type=Path,default=ROOT.parent/'SimLang-native-evidence'); ap.add_argument('--suite',choices=['default','a3r1-q2-poisson-tail','a3r1-q2-remaining','a3r1-q2-intercept','a3r1-q2','a3r1-q3','a3r1-package','a3r1-rc1-static','a3r1-rc2s-preflight','a3r1-supplied','a3r1-rc2-regression','a3r1-rc4-preflight','a3r1-a1-static','a3r1-a2-supplied','c3-math','c3-contracts','c3-adapters','c3-reconciliation','c4-reconciliation','c4-contributions','c4-moments','c4-regularity','c4-comparisons','c5-reconciliation','c5-plans','c5-nested','c5-custody','c5-checkpoint','c5-sequential','c5-extension','c6-reconciliation','c6-rp01','c6-profiles','c6-extension','c6-exports','c6-exports-non-rp09','c7-preflight','c7-null','c7-origin-request','c7-origin-lifecycle','c7-origin-public','c7-origin-reuse','c7-rp01-reconciled','c7-rp01-reconciled-r2','c7-adaptive','c7-weighted-tagged','c7-domain-selection','c7-adaptive-design','c7-integrated-design','c7-oracle','c7-oracle-r1','c7-known-premise','c7-composed-information','c7-structured-target','c7-source-structured-target','c7-structured-target-e3c','c7-structured-error','c7-conditional-generator','c7-batch-generator','c7-generator-custody','c7-integrated-generator','c7-estimator-contracts','c7-estimator-contracts-r1','c7-confidence-contracts','c7-confidence-contracts-r1','c7-interval-admission','c7-interval-diagnose-r1','c7-interval-admission-r1','c7-interval-admission-r2','c7-integrated-interval','c7-integrated-interval-r1','c7-integrated-interval-r2','c7-se-pair','c7-se-pair-r1','c7-se-pair-r2','c7-se-source','c7-se-integrated','c7-failure-evidence','c7-uncertain-reference','c7-source-enclosure','c7-registered-failure','c7-explicit-penalty','c7-operational-runtime','c7-integrated-operational','c7-scenario-difference','c7-shared-coupling','c7-integrated-comparison','c7-residual-inventory','c7-function-boundaries','c7-applicability-review','m1-lifecycle','m1-integration','m2-integration','finite-a','finite-b','finite-integrated','rc1','rc1-package-check','rc2','rc2s','rc2s-rc1-static','rc2s-rc2-deterministic','rc2s-history','rc3','rc3-rc1-static','rc3-rc2-deterministic','rc3-rc2s-preflight','rc3-history','rc4','rc4-rc1-static','rc4-rc2-deterministic','rc4-rc2s-preflight','rc4-rc3-preflight','rc4-history','a1r1','a1r1-rc1-static','a1r1-rc2s-preflight','a1r1-rc3-preflight','a1r1-history','a2r2-supplied','a2r1','a2r1-static-recovery','a2r1-covariance-regression','a2r1-moment-regression','a2r1-rc1-static','a2r1-rc2s-preflight','a2r1-rc3-preflight','c7-final-package'],default='default'); args=ap.parse_args()
    require(not git('status','--porcelain','--untracked-files=all').strip(),'commit or stash tracked/untracked changes before qualification')
    commit=git('rev-parse','HEAD').decode().strip()
    with tempfile.TemporaryDirectory(prefix='simlang-qualification-') as d:
        stage=Path(d);checkout(stage);p=stage/'SimLang';q=stage/'qualification'; n,r,h=verify(p)
        print(f'STATIC PASS: {n} package source hashes; {r} R files; commit {commit}',flush=True)
        if args.verify_only:return
        require(shutil.which('R') and shutil.which('Rscript'),'R and Rscript required')
        require(not args.profile_only or args.suite=='default','profile and qualification suite are mutually exclusive')
        suite='profile_native.R' if args.profile_only else {'default':'verify_native.R','a3r1-q2-poisson-tail':'a3-r1/verify-supplied.R','a3r1-q2-remaining':'a3-r1/verify-supplied.R','a3r1-q2-intercept':'a3-r1/verify-supplied.R','a3r1-q2':'a3-r1/verify-supplied.R','a3r1-q3':'a3-r1/verify-supplied.R','a3r1-package':'a3-r1/verify-supplied.R','a3r1-rc1-static':'rc1/verify.R','a3r1-rc2s-preflight':'rc2s/verify.R','a3r1-supplied':'a3-r1/verify-supplied.R','a3r1-rc2-regression':'rc2/verify.R','a3r1-rc4-preflight':'rc4/verify.R','a3r1-a1-static':'a1-r1/verify-resources.R','a3r1-a2-supplied':'a2-r2/verify-supplied.R','c3-math':'c2-8-verify_native.R','c3-contracts':'c3-6-verify_native.R','c3-adapters':'c3-7-verify_native.R','c3-reconciliation':'verify_native.R','c4-reconciliation':'verify_native.R','c4-contributions':'c4-3-verify_native.R','c4-moments':'c4-7-verify_native.R','c4-regularity':'c4-8-verify_native.R','c4-comparisons':'c4-9-verify_native.R','c5-reconciliation':'verify_native.R','c5-plans':'c5-plans.R','c5-nested':'c5-3-verify_native.R','c5-custody':'c5-custody.R','c5-checkpoint':'c5-5-verify_native.R','c5-sequential':'c5-6-verify_native.R','c5-extension':'c5-extension.R','c6-reconciliation':'verify_native.R','c6-rp01':'c6-9-rp01.R','c6-profiles':'c6-5-verify_native.R','c6-extension':'c6-6-verify_native.R','c6-exports':'c6-7-verify_native.R','c6-exports-non-rp09':'c6-7-verify_native.R','c7-preflight':'c7-6a-preflight.R','c7-null':'c7-6b-null.R','c7-origin-request':'c7-6c1-origin.R','c7-origin-lifecycle':'c7-6c2-origin.R','c7-origin-public':'c7-6c3-public.R','c7-origin-reuse':'c7-6c4-reuse.R','c7-rp01-reconciled':'c7-6c4-r1-rp01.R','c7-rp01-reconciled-r2':'c7-6c4-r2-rp01.R','c7-adaptive':'c7-6d-adaptive.R','c7-weighted-tagged':'c7-6e1a-design.R','c7-domain-selection':'c7-6e1b-selection.R','c7-adaptive-design':'c7-6e1c-adaptive-design.R','c7-integrated-design':'c7-6e1d-integrated-design.R','c7-oracle':'c7-6e2a-oracle.R','c7-oracle-r1':'c7-6e2a-r1-oracle.R','c7-known-premise':'c7-6e2b-known.R','c7-composed-information':'c7-6e2c-information.R','c7-structured-target':'c7-6e3a-structured.R','c7-source-structured-target':'c7-6e3b-source-target.R','c7-structured-target-e3c':'c7-6e3a-e3c-regression.R','c7-structured-error':'c7-6e3c-structured-error.R','c7-conditional-generator':'c7-6e4a-conditional.R','c7-batch-generator':'c7-6e4b-batches.R','c7-generator-custody':'c7-6e4c-custody.R','c7-integrated-generator':'c7-6e4d-integrated.R','c7-estimator-contracts':'c7-6e5a-estimator.R','c7-estimator-contracts-r1':'c7-6e5a-r1-estimator.R','c7-confidence-contracts':'c7-6e5b-confidence.R','c7-confidence-contracts-r1':'c7-6e5b-r1-confidence.R','c7-interval-admission':'c7-6e5c-admission.R','c7-interval-diagnose-r1':'c7-6e5c-r1-diagnose.R','c7-interval-admission-r1':'c7-6e5c-r1-admission.R','c7-interval-admission-r2':'c7-6e5c-r2-admission.R','c7-integrated-interval':'c7-6e5d-integrated.R','c7-integrated-interval-r1':'c7-6e5d-r1-integrated.R','c7-integrated-interval-r2':'c7-6e5d-r2-integrated.R','c7-se-pair':'c7-6e6a-se-pair.R','c7-se-pair-r1':'c7-6e6a-r1-se-pair.R','c7-se-pair-r2':'c7-6e6a-r2-se-pair.R','c7-se-source':'c7-6e6b-se-source.R','c7-se-integrated':'c7-6e6c-se-integrated.R','c7-failure-evidence':'c7-6e7a-failure.R','c7-uncertain-reference':'c7-6e7b-uncertain-reference.R','c7-source-enclosure':'c7-6e7c-source-enclosure.R','c7-registered-failure':'c7-6e7d-registered-failure.R','c7-explicit-penalty':'c7-6e8a-penalty.R','c7-operational-runtime':'c7-6e8b-runtime.R','c7-integrated-operational':'c7-6e8c-integrated.R','c7-scenario-difference':'c7-6e9a-scenario-difference.R','c7-shared-coupling':'c7-6e9b-coupling.R','c7-integrated-comparison':'c7-6e9c-integrated.R','c7-residual-inventory':'c7-6e10a-reconciliation.R','c7-function-boundaries':'c7-6e10b-architecture.R','c7-applicability-review':'c7-6e10c-applicability.R','c7-final-package':'c7-6f-final-package.R','m1-lifecycle':'m1/verify.R','m1-integration':'m1/verify.R','m2-integration':'m2/verify.R','finite-a':'finite-a/verify.R','finite-b':'finite-b/verify.R','finite-integrated':'finite-a/verify.R','rc1':'rc1/verify.R','rc1-package-check':'rc1/verify-portable-label.R','rc2':'rc2/verify.R','rc2s':'rc2s/verify.R','rc2s-rc1-static':'rc1/verify.R','rc2s-rc2-deterministic':'rc2/verify.R','rc2s-history':'rc2s/legacy-parity.R','rc3':'rc3/verify.R','rc3-rc1-static':'rc1/verify.R','rc3-rc2-deterministic':'rc2/verify.R','rc3-rc2s-preflight':'rc2s/verify.R','rc3-history':'rc2s/legacy-parity.R','rc4':'rc4/verify.R','rc4-rc1-static':'rc1/verify.R','rc4-rc2-deterministic':'rc2/verify.R','rc4-rc2s-preflight':'rc2s/verify.R','rc4-rc3-preflight':'rc3/verify.R','rc4-history':'rc2s/legacy-parity.R','a1r1':'a1-r1/verify-resources.R','a1r1-rc1-static':'rc1/verify.R','a1r1-rc2s-preflight':'rc2s/verify.R','a1r1-rc3-preflight':'rc3/verify.R','a1r1-history':'rc2s/legacy-parity.R','a2r2-supplied':'a2-r2/verify-supplied.R','a2r1':'a2-r1/verify-arithmetic.R','a2r1-static-recovery':'a2-r1/verify-arithmetic.R','a2r1-covariance-regression':'rc2/verify.R','a2r1-moment-regression':'c4-3-verify_native.R','a2r1-rc1-static':'rc1/verify.R','a2r1-rc2s-preflight':'rc2s/verify.R','a2r1-rc3-preflight':'rc3/verify.R'}[args.suite]
        require((q/suite).is_file(),'selected suite unavailable')
        ev=args.evidence_dir.expanduser().resolve();require(ROOT.resolve()!=ev and ROOT.resolve() not in ev.parents,'evidence must be outside repository');ev.mkdir(parents=True,exist_ok=True)
        work=Path(tempfile.mkdtemp(prefix=commit[:12]+'_',dir=ev));lib=work/'library';lib.mkdir()
        print('Evidence:',work,flush=True)
        (work/'source-identity.txt').write_text(f'commit={commit}\nmanifest_sha256={h}\nsuite={suite}\n',encoding='utf-8')
        def run(argv):
            with (work/'native.log').open('a',encoding='utf-8') as log:
                log.write('\nCOMMAND: '+repr(argv)+'\n');log.flush()
                proc=subprocess.Popen(argv,cwd=work,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,encoding='utf-8',errors='replace')
                for line in proc.stdout:print(line,end='',flush=True);log.write(line);log.flush()
                require(proc.wait()==0,'native command failed; '+str(work/'native.log'))
        if args.suite=='c7-preflight':
            run(['python3','-B',str(q/'c7-6a-preflight.py')])
        if args.suite=='c7-function-boundaries':
            import csv
            baseline=stage/'e10b-baseline';baseline.mkdir()
            with (stage/'planning/phase5-closure/c7-6e10a/CURRENT_OWNERSHIP.tsv').open(encoding='utf-8',newline='') as fh:
                for row in csv.DictReader(fh,delimiter='\t'):
                    if row['delta']!='CHANGED':continue
                    blob=row['prior_blob'];require(re.fullmatch('[0-9a-f]{40}',blob),'invalid prior blob')
                    data=git('cat-file','blob',blob)
                    require(hashlib.sha1(b'blob '+str(len(data)).encode()+b'\0'+data).hexdigest()==blob,'prior blob mismatch')
                    (baseline/Path(row['path']).name).write_bytes(data)
            require(len(list(baseline.glob('*.R')))==19,'prior source coverage')
        if args.suite=='c7-applicability-review':
            run(['python3','-B',str(stage/'planning/phase5-closure/c7-6e10c/verify_decisions.py')])
        if args.suite=='c7-residual-inventory':
            run(['python3','-B',str(stage/'planning/phase5-closure/c7-6e10a/verify_reconciliation.py')])
        if args.suite=='rc1-package-check':
            parent='3b0f641825bf8537ae8905c3bb746e10c2df4473'
            require(git('rev-parse','HEAD^').decode().strip()==parent,'exact failed RC1 package-check parent required')
            changed=set(git('diff','--name-only',parent,'HEAD','--','SimLang').decode().splitlines())
            require(changed=={'SimLang/R/package-interface.R','SimLang/inst/provenance/integrated-source.sha256',
                'SimLang/inst/provenance/manifest.sha256'},'unexpected package changes outside the portability correction')
            prior=git('show',parent+':SimLang/R/package-interface.R')
            label='RC1 Q1\u2013Q10'.encode()
            require(prior.count(label)==1 and (p/'R/package-interface.R').read_bytes()==prior.replace(label,b'RC1 Q1-Q10'),
                'only the capability evidence label may change in this package-check-only correction')
            print('RC1 PACKAGE CORRECTION SCOPE PASS: one ASCII evidence label and regenerated manifests',flush=True)
        run(['Rscript','--vanilla','-e','print(sessionInfo()); stopifnot(getRversion() >= "4.5.2", requireNamespace("digest", quietly=TRUE)); print(packageVersion("digest"))'])
        v=re.search(r'^Version:\s*(\S+)',(p/'DESCRIPTION').read_text(),re.M).group(1)
        run(['R','CMD','build',str(p)]);a=work/f'SimLang_{v}.tar.gz';require(a.is_file(),'missing built package')
        run(['R','CMD','INSTALL','--library='+str(lib),str(a)])
        im=lib/'SimLang/provenance/integrated-source.sha256';require(sha(im)==h,'installed manifest mismatch')
        if args.suite in ('m1-lifecycle','m1-integration'):
            stage_name='D' if args.suite=='m1-lifecycle' else 'E'
            run(['Rscript','--vanilla',str(q/suite),str(stage),str(lib),stage_name])
        elif args.suite=='finite-integrated':
            for focused in ('finite-a/verify.R','finite-b/verify.R',
                            'c7-6e1d-integrated-design.R','c7-6e2c-information.R',
                            'c7-6e4d-integrated.R','c7-6e8c-integrated.R'):
                run(['Rscript','--vanilla',str(q/focused),str(q),str(lib)])
            run(['Rscript','--vanilla',str(q/'m1/verify.R'),str(stage),str(lib),'E'])
            os.environ['M2_EVIDENCE_DIR']=str(work/'m2-evidence')
            run(['Rscript','--vanilla',str(q/'m2/verify.R'),str(stage),str(lib)])
        elif args.suite=='c6-exports-non-rp09':
            run(['Rscript','--vanilla',str(q/suite),str(q),str(lib),'non-rp09'])
        elif args.suite in ('a3r1-supplied','a3r1-q2','a3r1-q2-remaining','a3r1-q2-poisson-tail','a3r1-q2-intercept','a3r1-q3','a3r1-package'):
            mode={'a3r1-q2':'Q2','a3r1-q2-remaining':'Q2-remaining','a3r1-q2-poisson-tail':'Q2-poisson-tail','a3r1-q2-intercept':'Q2-intercept','a3r1-q3':'Q3','a3r1-package':'static-only'}.get(args.suite,'all')
            run(['/usr/bin/time','-v','-o',str(work/'supplied-linux-time.txt'),
                 'Rscript','--vanilla',str(q/suite),str(stage),str(lib),mode])
        elif args.suite=='a3r1-a1-static':
            for name in ('resources','applicability'):
                script=work/f'a1-{name}-guarded.R'
                script.write_text((q/'a3-r1/no-scientific-work.R').read_text()+
                    (q/f'a1-r1/verify-{name}.R').read_text(),encoding='utf-8')
                run(['Rscript','--vanilla',str(script),str(stage),str(lib)])
        elif args.suite=='a3r1-a2-supplied':
            prior=(q/suite).read_text(encoding='utf-8')
            require(prior.count('=="0.0.0.9209"')==1,'A2-R2 baseline version gate missing')
            script=work/'a2-r2-supplied-versioned.R'
            script.write_text(prior.replace('=="0.0.0.9209"','=="0.0.0.9210"'),encoding='utf-8')
            run(['Rscript','--vanilla',str(script),str(stage),str(lib)])
        elif args.suite=='a3r1-rc4-preflight':
            script=work/'rc4-guarded-preflight.R'
            script.write_text((q/'a3-r1/no-scientific-work.R').read_text()+
                (q/'a3-r1/historical-fit-meter.R').read_text()+
                (q/suite).read_text()+'\nfinish_historical_meter()\n',encoding='utf-8')
            run(['Rscript','--vanilla',str(script),str(stage),str(lib),'preflight'])
        elif args.suite=='a2r2-supplied':
            run(['Rscript','--vanilla',str(q/suite),str(stage),str(lib)])
        elif args.suite in ('a2r1','a2r1-static-recovery'):
            require(Path('/usr/bin/time').is_file(),'Linux time tool required for A2-R1')
            for part in ('arithmetic','prospective','custody'):
                peak=work/f'a2r1-{part}-linux-time.txt'
                mode=['empty-only'] if args.suite=='a2r1-static-recovery' and part=='custody' else []
                run(['/usr/bin/time','-v','-o',str(peak),'Rscript','--vanilla',
                     str(q/f'a2-r1/verify-{part}.R'),str(stage),str(lib),*mode])
                print(peak.read_text(encoding='utf-8'),flush=True)
            run(['Rscript','--vanilla',str(q/'a2-r1/independent-references.R'),str(work/'a2r1-evidence')])
            run(['Rscript','--vanilla',str(q/'a2-r1/verify-independent-tables.R'),str(stage)])
        elif args.suite in ('a2r1-covariance-regression','a3r1-rc2-regression'):
            source=(q/suite).read_text(encoding='utf-8')
            prefix=source.split('\nentries<-fn("sl_rc2_adapter_registry_local")()',1)
            require(len(prefix)==2,'historical covariance regression boundary missing')
            # Preserve the historical file. Version the single intentional
            # disposition change for a source-certified decimal covariance.
            old='off("Q11",eval_expr("MVNormal(vector([0,0]),matrix([[1,0.1],[0.1,1]]))"),"Unavailable","COVARIANCE_MEMBERSHIP_UNRESOLVED")'
            new=('off("Q11",kernel("sl_rc2_covariance_local",matrix(c(1,0.1,0.1,1),2),FALSE),'
                 '"Unavailable","COVARIANCE_MEMBERSHIP_UNRESOLVED")\n'
                 'check("Q6",eval_expr("MVNormal(vector([0,0]),matrix([[1,0.1],[0.1,1]]))")$status=="Available")')
            require(prefix[0].count(old)==1,'historical covariance control changed unexpectedly')
            script=work/'rc2-supplied-regression.R'
            validated=prefix[0].replace(old,new)
            if args.suite=='a3r1-rc2-regression':
                guard=(q/'a3-r1/no-scientific-work.R').read_text()
                meter=(q/'a3-r1/historical-fit-meter.R').read_text()
                script.write_text(guard+meter+validated+
                    '\nentries<-fn("sl_rc2_adapter_registry_local")()'+prefix[1]+
                    '\nfinish_historical_meter()\n',encoding='utf-8')
            else:
                script.write_text(validated+
                    '\ncat("RC2 supplied regression PASS; ",sum(counts)," focused assertions\n",sep=""); print(counts)\n',
                    encoding='utf-8')
            run(['Rscript','--vanilla',str(script),str(stage),str(lib),'deterministic'])
        elif args.suite in ('a3r1-rc1-static','a3r1-rc2s-preflight'):
            from runpy import run_path
            _,prior,mode=args.suite.split('-')
            script=work/f'a3r1-{prior}-versioned-regression.R'
            materialize=run_path(str(q/'a3-r1/versioned_regression.py'))['materialize']
            materialize(q,prior,script)
            run(['Rscript','--vanilla',str(script),str(stage),str(lib),mode])
        elif args.suite in ('a2r1-rc1-static','a2r1-rc2s-preflight','a2r1-rc3-preflight'):
            from runpy import run_path
            _,prior,mode=args.suite.split('-')
            script=work/f'a2r1-{prior}-versioned-regression.R'
            materialize=run_path(str(q/'a2-r1/versioned_regression.py'))['materialize']
            materialize(q,prior,script)
            run(['Rscript','--vanilla',str(script),str(stage),str(lib),mode])
        elif args.suite=='a2r1-moment-regression':
            # Run the original supplied-value assertions verbatim, stopping
            # ahead of each script's historical scientific execution tail.
            stops={'c4-3':'for(f0 in','c4-7':'source<-paste', 'c4-8':'source<-paste','c4-9':'for(f0 in'}
            for label,marker in stops.items():
                name=q/f'{label}-verify_native.R'
                prefix=name.read_text(encoding='utf-8').split('\n'+marker,1)
                require(len(prefix)==2,'historical pure regression boundary missing: '+label)
                script=work/f'{label}-supplied-regression.R'
                script.write_text(prefix[0]+f'\ncat("{label} supplied regression PASS; ",k," focused assertions\\n",sep="")\n',encoding='utf-8')
                run(['Rscript','--vanilla',str(script),str(q),str(lib)])
        elif args.suite=='a1r1':
            require(Path('/usr/bin/time').is_file(),'Linux time tool required for A1-R1 qualification measurements')
            for part in ('resources','applicability','integrated'):
                peak=work/f'a1r1-{part}-linux-time.txt'
                run(['/usr/bin/time','-v','-o',str(peak),'Rscript','--vanilla',
                     str(q/f'a1-r1/verify-{part}.R'),str(stage),str(lib)])
                print(peak.read_text(encoding='utf-8'),flush=True)
        elif args.suite in ('rc1','rc2','rc2s','rc3','rc4'):
            run(['Rscript','--vanilla',str(q/suite),str(stage),str(lib)])
        elif args.suite in ('rc2s-rc1-static','rc2s-rc2-deterministic',
                            'rc3-rc1-static','rc3-rc2-deterministic','rc3-rc2s-preflight',
                            'rc4-rc1-static','rc4-rc2-deterministic','rc4-rc2s-preflight','rc4-rc3-preflight',
                            'a1r1-rc1-static','a1r1-rc2s-preflight','a1r1-rc3-preflight'):
            mode=args.suite.rsplit('-',1)[-1]
            run(['Rscript','--vanilla',str(q/suite),str(stage),str(lib),mode])
        elif args.suite in ('rc2s-history','rc3-history','rc4-history','a1r1-history'):
            run(['Rscript','--vanilla',str(q/suite),str(stage),str(lib)])
            run(['Rscript','--vanilla',str(q/'m1/verify.R'),str(stage),str(lib),'A'])
            run(['Rscript','--vanilla',str(q/'m2/verify.R'),str(stage),str(lib),'A'])
            run(['Rscript','--vanilla',str(q/'c7-6e2c-information.R'),str(q),str(lib)])
        elif args.suite=='m2-integration':
            os.environ['M2_EVIDENCE_DIR']=str(work/'m2-evidence')
            run(['Rscript','--vanilla',str(q/suite),str(stage),str(lib)])
        else:
            run(['Rscript','--vanilla',str(q/suite),str(q),str(lib)])
        if args.suite in ('a3r1-package','c7-final-package','m1-integration','m2-integration','finite-a','finite-b','finite-integrated','rc1','rc1-package-check','rc2','rc2s','rc3','rc4','a1r1','a2r1','a2r1-static-recovery'):
            (work/'final-tarball.sha256').write_text(sha(a)+'  '+a.name+'\n',encoding='utf-8')
            os.environ['_R_CHECK_CRAN_INCOMING_REMOTE_']='false'
            os.environ['_R_CHECK_CRAN_INCOMING_']='false'
            os.environ['_R_CHECK_FORCE_SUGGESTS_']='true'
            run(['R','CMD','check','--no-manual',str(a)])
            log=work/'SimLang.Rcheck/00check.log'
            require(log.is_file(),'R CMD check log missing')
            text=log.read_text(encoding='utf-8',errors='replace')
            require('Status: OK' in text.splitlines(),'R CMD check not Status OK; inspect full retained log')
            print(({'a3r1-package':'A3-R1 exact candidate','m1-integration':'M1E','m2-integration':'M2F','finite-a':'FINITE-A','finite-b':'FINITE-B','finite-integrated':'FINITE-INTEGRATED','rc1':'RC1 Q10','rc1-package-check':'RC1 Q10','rc2':'RC2 Q12','rc2s':'RC2S S6','rc3':'RC3 Q10','rc4':'RC4 Q10','a1r1':'A1-R1','a2r1':'A2-R1','a2r1-static-recovery':'A2-R1 static recovery'}.get(args.suite,'C7.6F'))+' FINAL R CMD CHECK STATUS OK; exact tarball '+sha(a),flush=True)
        (work/'disposition.txt').write_text(('Diagnostic only; no native qualification claimed.\n' if args.profile_only else 'Focused native runner returned success; interpret its scoped assertions and limitations.\n'),encoding='utf-8')
        print('Evidence:',work,flush=True)
if __name__=='__main__':main()
