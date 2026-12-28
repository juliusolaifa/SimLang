from pathlib import Path
import hashlib, subprocess, tempfile, zipfile, sys, shutil, os, re
root=Path(__file__).resolve().parent
sha=lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
def require(ok,msg):
    if not ok: raise SystemExit('FAIL: '+msg)
seen=set()
for line in (root/'SHA256SUMS').read_text().splitlines():
    h,n=line.split('  ',1); require(n not in seen and sha(root/n)==h,n); seen.add(n)
require(seen=={p.relative_to(root).as_posix() for p in root.rglob('*') if p.is_file() and p!=root/'SHA256SUMS'},'bundle coverage')
p=root/'SimLang'; m=p/'inst/provenance/integrated-source.sha256'
for line in m.read_text().splitlines():
    h,n=line.split('  ',1); require(sha(p/n)==h,n)
require(sha(m)==(m.parent/'manifest.sha256').read_text().strip(),'manifest digest')
with zipfile.ZipFile(root/'SimLang_S0F_C_Package_Construction_v1.0.0.zip') as z:
    prefix='SimLang_S0F_C_Package_Construction_v1.0.0/SimLang/'
    names=[n for n in z.namelist() if n.startswith(prefix+'R/') and n.endswith('.R')]
    require(len(names)==32 and len(list((p/'R').glob('*.R')))==32,'R source count')
    for n in names+[prefix+'NAMESPACE']+[prefix+'inst/unicode/'+n for n in ['compose.tsv','nfd.tsv','nfkd.tsv','properties.tsv']]:
        require(z.read(n)==(p/n[len(prefix):]).read_bytes(),n)
print('STATIC PASS: bundle, 53 source fingerprints, 32 unchanged R files, namespace and four tables',flush=True)
if '--static' in sys.argv: sys.exit(0)
results=Path(tempfile.mkdtemp(prefix='S0FF_final_native_',dir=root.parent))
print('Persistent evidence:',results,flush=True)
with tempfile.TemporaryDirectory(prefix='simlang-final-') as t:
    d=Path(t); shutil.copytree(p,d/'SimLang'); lib=d/'checklib';lib.mkdir()
    def run(args,name):
        with (results/name).open('w') as log:
            proc=subprocess.Popen(args,cwd=d,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,errors='replace')
            for line in proc.stdout: print(line,end='',flush=True);log.write(line);log.flush()
            return proc.wait()
    require(run(['Rscript','--vanilla','-e','print(sessionInfo()); stopifnot(getRversion() >= "4.5.2", requireNamespace("digest", quietly=TRUE)); print(packageVersion("digest"))'],'environment.log')==0,'environment')
    require(run(['R','CMD','build',str(d/'SimLang')],'build.log')==0,'build')
    archive=d/'SimLang_0.0.0.9000.tar.gz';shutil.copy2(archive,results/archive.name)
    rc=run(['R','CMD','check','--no-manual','--library='+str(lib),str(archive)],'check-console.log')
    check=d/'SimLang.Rcheck'
    if check.exists(): shutil.copytree(check,results/'SimLang.Rcheck',ignore=shutil.ignore_patterns('SimLang'))
    statuses=re.findall(r'^Status:.*$',(results/'check-console.log').read_text(),re.M)
    require(rc==0 and statuses==['Status: OK'],'native check; see '+str(results))
    # Check the exact installed provenance and retained licensing resources.
    require(run(['Rscript','--vanilla','-e','args <- commandArgs(TRUE); .libPaths(c(args[1], .libPaths())); ns <- loadNamespace("SimLang"); f <- get("sl_installed_manifest", ns); stopifnot(identical(digest::digest(file=f(), algo="sha256", serialize=FALSE), args[2]), file.exists(system.file("unicode", "LICENSE.txt", package="SimLang")), file.exists(system.file("LICENSE-MIT.txt", package="SimLang"))); invisible(get("sl_installed_profile", ns)()); cat("FINAL INSTALLED RESOURCE PASS\\n")',str(lib),sha(m)],'resource-check.log')==0,'installed resources')
    (results/'disposition.txt').write_text('Status: OK\nInstalled resource check PASS\nFinal signoff pending; not frozen.\n')
print('Evidence:',results)
print('S0F-F FINAL CANDIDATE NATIVE PASS; final signoff pending')
