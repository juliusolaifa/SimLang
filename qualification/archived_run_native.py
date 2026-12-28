#!/usr/bin/env python3
from pathlib import Path
import hashlib, subprocess, tempfile, shutil, sys, os
root=Path(__file__).resolve().parent

def require(ok, msg):
    if not ok: raise SystemExit(msg)
def verify(directory, manifest, complete=False):
    seen=set()
    for line in manifest.read_text(encoding='utf-8').splitlines():
        sha,name=line.split('  ',1); p=directory/name
        require(name not in seen and p.is_file() and directory.resolve() in p.resolve().parents, f'Invalid manifest path: {name}')
        require(hashlib.sha256(p.read_bytes()).hexdigest()==sha, f'Hash mismatch: {name}');seen.add(name)
    if complete:
        actual={p.relative_to(directory).as_posix() for p in directory.rglob('*') if p.is_file() and p!=manifest}
        require(actual==seen,'Bundle coverage mismatch')
    return len(seen)
n=verify(root,root/'SHA256SUMS',True)
p=root/'SimLang'; m=p/'inst/provenance/integrated-source.sha256'
k=verify(p,m)
require(hashlib.sha256(m.read_bytes()).hexdigest()==(m.parent/'manifest.sha256').read_text().strip(),'Manifest digest mismatch')
print(f'PASS: {n} bundle hashes, {k} package source hashes; static only',flush=True)
if '--verify-only' in sys.argv:sys.exit(0)
require(shutil.which('R') and shutil.which('Rscript'),'R and Rscript required')
# Keep evidence outside the immutable bundle and ordinary R library.
work=Path(tempfile.mkdtemp(prefix='W1D3_native_',dir=root.parent)); lib=work/'library';lib.mkdir()
print('Evidence:',work,flush=True)
env=os.environ.copy()
def run(argv):
    with (work/'native.log').open('a',encoding='utf-8') as log:
        log.write('\nCOMMAND: '+repr(argv)+'\n');log.flush()
        proc=subprocess.Popen(argv,cwd=work,env=env,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,encoding='utf-8',errors='replace')
        for line in proc.stdout: print(line,end='',flush=True);log.write(line);log.flush()
        require(proc.wait()==0,'Native command failed; inspect '+str(work/'native.log'))
run(['Rscript','--vanilla','-e','stopifnot(getRversion() >= "4.5.2", requireNamespace("digest", quietly=TRUE))'])
run(['R','CMD','build',str(p)])
archive=work/'SimLang_0.0.0.9010.tar.gz';require(archive.is_file(),'Expected archive missing')
run(['R','CMD','INSTALL','--library='+str(lib),str(archive)])
run(['Rscript','--vanilla',str(root/'verify_native.R'),str(root),str(lib)])
print('Evidence:',work,flush=True)
