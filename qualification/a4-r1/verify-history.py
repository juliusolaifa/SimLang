"""Run the adopted historical supplied and static slices without new science."""
from concurrent.futures import ThreadPoolExecutor
import hashlib
from pathlib import Path
from runpy import run_path
import subprocess
import sys

root, evidence, lib = (Path(v).resolve() for v in sys.argv[1:])
q = root / "qualification"
guard = (q / "a3-r1/no-scientific-work.R").read_text() + """
for (n in c("lm","lm.fit","glm","glm.fit"))
    suppressMessages(trace(n,where=asNamespace("stats"),print=FALSE,
        tracer=quote(stop("historical regression excludes every statistical optimizer"))))
for (n in c("sl_m1_unit_local","sl_w1d4_core_validated","sl_finite_graph_unit_local"))
    suppressMessages(trace(n,where=asNamespace("SimLang"),print=FALSE,
        tracer=quote(stop("historical regression excludes scientific realization"))))
"""
suites = {
    "a3-static": ("a3-r1/verify-supplied.R", root, "static-only"),
    "a1-resources": ("a1-r1/verify-resources.R", root, None),
    "a1-applicability": ("a1-r1/verify-applicability.R", root, None),
    "a2-supplied": ("a2-r2/verify-supplied.R", root, None),
    "a2-moments": ("a2-r1/verify-arithmetic.R", root, None),
    "rc4-preflight": ("rc4/verify.R", root, "preflight"),
    "information": ("c7-6e2c-information.R", q, None),
    "m1-static": ("m1/verify.R", root, "A"),
    "m2-static": ("m2/verify.R", root, "A"),
    "c3-roles": ("c3-4-verify_native.R", q, None),
    "w2b1": ("w2b1-verify_native.R", q, None),
    "w2b2": ("w2b2-verify_native.R", q, None),
    "w1f1": ("w1f1-verify_native.R", q, None),
    "w1f2": ("w1f2-verify_native.R", q, None),
    "c4-3": ("c4-3-verify_native.R", q, None),
    "c4-7": ("c4-7-verify_native.R", q, None),
    "c4-8": ("c4-8-verify_native.R", q, None),
    "rc1-static": ("rc1/verify.R", root, "static"),
    "rc2-supplied": ("rc2/verify.R", root, "deterministic"),
    "rc2s-preflight": ("rc2s/verify.R", root, "preflight"),
    "rc3-preflight": ("rc3/verify.R", root, "preflight"),
}

def replace_exact(text, old, new):
    if text.count(old) != 1:
        raise ValueError(f"exact historical selection missing: {old}")
    return text.replace(old, new)

def materialize(label, source, out):
    original = source.read_text(encoding="utf-8")
    text = original
    if label in {"rc1-static", "rc2s-preflight", "rc3-preflight"}:
        name = label.split("-")[0]
        adapter = "a2-r1" if name == "rc3" else "a3-r1"
        target = out / "versioned.R"
        run_path(str(q / adapter / "versioned_regression.py"))["materialize"](q, name, target)
        text = target.read_text(encoding="utf-8")
    if label in {"a3-static", "a2-supplied"}:
        version = "0.0.0.9210" if label == "a3-static" else "0.0.0.9209"
        text = replace_exact(text, f'=="{version}"', '=="0.0.0.9211"')
    if label == "c3-roles":
        for old in ('run("c3-3-verify_native.R")','run("w2b2-verify_native.R")'):
            text = replace_exact(text, old, '# Nested runner is recorded separately or inherited.')
    cut = {"c4-3":"for(f0 in", "c4-7":"source<-paste", "c4-8":"source<-paste",
           "w1f1":"a <- setup(base,", "w1f2":"make2 <- function",
           "rc2-supplied":'entries<-fn("sl_rc2_adapter_registry_local")()'}.get(label)
    if cut:
        head, marker, _ = text.partition("\n" + cut)
        if not marker:
            raise ValueError(f"missing supplied-only boundary for {label}")
        text = head
        if label == "rc2-supplied":
            # The original public-inventory assertions predate RC2S and RC4.
            # Those exact versioned inventories are checked by their own scopes.
            start = text.index('\ncheck("Q1",length(')
            end = text.index('\nnear("Q2",', start)
            text = text[:start] + text[end:]
            old = 'off("Q11",eval_expr("MVNormal(vector([0,0]),matrix([[1,0.1],[0.1,1]]))"),"Unavailable","COVARIANCE_MEMBERSHIP_UNRESOLVED")'
            new = 'near("Q11",getq(law("MVNormal(vector([0,0]),matrix([[1,0.1],[0.1,1]]))"),"covariance")$value,c(1,.1,.1,1))'
            text = replace_exact(text, old, new)
            text += '\nfor(j in names(counts)[counts>0L])cat(j,counts[[j]],"assertions.\\n")\nk <- sum(counts)'
        text += f'\ncat("{label} supplied PASS.", k, "assertions.\\n")\n'
    if label in {"m1-static","m2-static"}:
        function = "need" if label == "m2-static" else "check"
        head = f'{function} <- function('
        start = text.index(head)
        end = text.index("{\n", start) + 2
        text = ('a4_inherited_checks<-0L\n' + text[:end] +
                '    a4_inherited_checks<<-a4_inherited_checks+1L\n' + text[end:])
        start = text.index('\nif (' if label=="m1-static" else '\nif(length(args)==3L')
        if label=="m1-static":
            start = text.index('\nif (stage=="A")')
        text = text[:start] + '\ncat("Guarded",a4_inherited_checks,"assertions.\\n")' + text[start:]
    # A2 probes three invalid sampler calls. Its own guard stops stream open;
    # retain that boundary while allowing the three required early refusals.
    scoped_guard = guard.replace('"sl_rc2_sample_local",', '') if label == "a2-moments" else guard
    return scoped_guard + "\n" + text

def run_case(entry):
    label, (path, first_arg, scope) = entry
    out = evidence / "historical-scopes" / label
    out.mkdir(parents=True, exist_ok=True)
    source = q / path
    script = out / "guarded.R"
    script.write_text(materialize(label, source, out), encoding="utf-8")
    log_path = evidence / f"regression-{label}.log"
    with log_path.open("w", encoding="utf-8") as log:
        log.write(f"Scoped inherited regression {label}\n"
                  f"Historical source {path} {hashlib.sha256(source.read_bytes()).hexdigest()}\n"
                  f"Guarded source SHA-256 {hashlib.sha256(script.read_bytes()).hexdigest()}\n")
        log.flush()
        cmd = ["Rscript", "--vanilla", str(script), str(first_arg), str(lib)]
        if scope:
            cmd.append(scope)
        result = subprocess.run(cmd, cwd=out, stdout=log, stderr=subprocess.STDOUT, check=False)
    return label, result.returncode, log_path.read_text(encoding="utf-8")

with ThreadPoolExecutor(max_workers=4) as pool:
    results = list(pool.map(run_case, suites.items()))
for label, returncode, log in results:
    print(log, end="", flush=True)
    if returncode:
        print(f"FAILED inherited regression {label} ({returncode})", flush=True)
if any(result[1] for result in results):
    raise SystemExit(1)
print(f"All {len(results)} guarded historical regression slices passed.", flush=True)
