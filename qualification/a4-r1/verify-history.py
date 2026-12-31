"""Run the inherited no-work regression slices against this package."""
from pathlib import Path
from runpy import run_path
import subprocess
import sys

root, evidence, lib = (Path(v).resolve() for v in sys.argv[1:])
q = root / "qualification"
launch = ["Rscript", "--vanilla"]
guard = (q / "a3-r1/no-scientific-work.R").read_text() + """
for (n in c("lm","lm.fit","glm","glm.fit"))
    suppressMessages(trace(n,where=asNamespace("stats"),print=FALSE,
        tracer=quote(stop("historical regression excludes every statistical optimizer"))))
"""
reference = {
    "a3-static": ("a3-r1/verify-supplied.R", root, "static-only"),
    "a1-resources": ("a1-r1/verify-resources.R", root, None),
    "a1-applicability": ("a1-r1/verify-applicability.R", root, None),
    "a2-supplied": ("a2-r2/verify-supplied.R", root, None),
    "rc4-preflight": ("rc4/verify.R", root, "preflight"),
    "information": ("c7-6e2c-information.R", q, None),
    "m1-static": ("m1/verify.R", root, "A"),
    "m2-static": ("m2/verify.R", root, "A"),
    "c3-roles": ("c3-4-verify_native.R", q, None),
    "rc1-static": (None, root, "static"),
    "rc2s-preflight": (None, root, "preflight"),
    "rc3-preflight": (None, root, "preflight"),
}

def inherited_text(label, path):
    if path:
        text = (q / path).read_text(encoding="utf-8")
        if label in {"a3-static", "a2-supplied"}:
            version = "0.0.0.9210" if label == "a3-static" else "0.0.0.9209"
            old = f'=="{version}"'
            if text.count(old) != 1:
                raise ValueError("inherited package-version assertion changed")
            text = text.replace(old, '=="0.0.0.9211"')
        if label == "c3-roles":
            for old in ('run("c3-3-verify_native.R")','run("w2b2-verify_native.R")'):
                if text.count(old) != 1:
                    raise ValueError("historical nested suite boundary changed")
                text = text.replace(old,'# Nested historical runner excluded by the supplied-role scope.')
        return text
    name = label.split("-")[0]
    adapter = "a3-r1" if name in {"rc1", "rc2s"} else "a2-r1"
    target = evidence / f"materialized-{label}.R"
    run_path(str(q / adapter / "versioned_regression.py"))["materialize"](q, name, target)
    return target.read_text(encoding="utf-8")

for label, (path, first_arg, scope) in reference.items():
    script = evidence / f"{label}-guarded.R"
    script.write_text(guard + "\n" + inherited_text(label, path), encoding="utf-8")
    cmd = [*launch, str(script), str(first_arg), str(lib), *([scope] if scope else [])]
    with (evidence / f"regression-{label}.log").open("w", encoding="utf-8") as log:
        log.write(f"Scoped inherited regression {label}\n")
        log.flush()
        result = subprocess.run(cmd, cwd=evidence, stdout=log, stderr=subprocess.STDOUT, check=False)
    if result.returncode:
        print((evidence / f"regression-{label}.log").read_text(), flush=True)
        raise SystemExit(result.returncode)
    print((evidence / f"regression-{label}.log").read_text(), flush=True)

for version, stop in {"c4-3": "for(f0 in", "c4-7": "source<-paste", "c4-8": "source<-paste"}.items():
    historical = (q / f"{version}-verify_native.R").read_text(encoding="utf-8")
    pieces = historical.split("\n" + stop, 1)
    if len(pieces) != 2:
        raise ValueError(f"registered supplied-only cut point missing for {version}")
    script = evidence / f"{version}-supplied.R"
    script.write_text(guard + pieces[0] + f'\ncat("{version} supplied PASS.", k, "assertions.\\n")\n')
    log_path = evidence / f"regression-{version}.log"
    with log_path.open("w") as log:
        result = subprocess.run([*launch,str(script),str(q),str(lib)],cwd=evidence,stdout=log,
                                stderr=subprocess.STDOUT,check=False)
    print(log_path.read_text(),flush=True)
    if result.returncode:
        raise SystemExit(result.returncode)
