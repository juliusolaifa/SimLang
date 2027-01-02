"""Source binding and governed native evidence for the ordered fit ports."""

import argparse
import hashlib
import importlib.util
import json
from pathlib import Path
import zipfile

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location("governed_fits", HERE.parent / "p6-m1-s3b/qualify.py")
FIT = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(FIT)
q, rows = FIT.q, FIT.rows

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--binary", type=Path, required=True)
parser.add_argument("--evidence", type=Path, required=True)
parser.add_argument("--archive", type=Path)
args = parser.parse_args()
binary, evidence = args.binary.resolve(), args.evidence.resolve()
evidence.mkdir()

base = (HERE.parent / "p6-m1-s3b/GovernedRegression.sl").read_text()
for role, local in [("Full", "full"), ("Restricted", "restricted")]:
    slot = f"    target {role}Coefficients : ℝ(2)\n"
    base = base.replace(f"    target {role}Intercept", slot + f"    target {role}Intercept")
    anchor = "    output full_intercept :" if role == "Full" else "    output restricted_intercept :"
    base = base.replace(anchor, (
        f"    output {local}_point : Estimate({role}Coefficients) = coefficients({local})\n"
        f"    output {local}_model_se : StandardError({role}Coefficients) = model_standard_errors({local})\n"
        + anchor
    ))
    base = base.replace(f"        {local}_intercept : ℝ = beta0", (
        f"        {local}_coefficients : ℝ(2) = vector([beta0, beta1])\n"
        f"        {local}_intercept : ℝ = beta0"
    ))
    base = base.replace(f"{role}Intercept = targets.{local}_intercept", (
        f"{role}Coefficients = targets.{local}_coefficients, {role}Intercept = targets.{local}_intercept"
    ))

source = evidence / "ordered-fit-ports.sl"
source.write_text(base)
root = evidence / "native"
if args.archive is None:
    result = q.cli(binary, evidence, "run", "--fresh", str(source), "--root", str(root),
                   "--occurrence", "registered-fit-vector-custody", name="ordered-fit-ports")
    q.require(result.returncode == 0, result.stderr.decode())
    native_report = result.stdout
else:
    archive_hash = "5e1af9d59b741bb181521f6541da425c8893fd58741b1a266fc9eb04f30c6f62"
    q.require(hashlib.sha256(args.archive.read_bytes()).hexdigest() == archive_hash,
              "incorrect original Linux archive")
    with zipfile.ZipFile(args.archive) as archive:
        manifest = archive.read("EVIDENCE.sha256").decode().splitlines()
        q.require(len(set(archive.namelist())) == len(archive.namelist()), "duplicate archive entry")
        for check in manifest:
            digest, stored_name = check.split(maxsplit=1)
            name = stored_name.removeprefix("./")
            payload = archive.read(name)
            q.require(hashlib.sha256(payload).hexdigest() == digest, "original evidence digest differs")
            if name.startswith("projections/native/"):
                local = Path(name).relative_to("projections")
                q.require(".." not in local.parts, "unsafe stored file name")
                target = evidence / local
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_bytes(payload)
        q.require(archive.read("projections/ordered-fit-ports.sl") == source.read_bytes(),
                  "archived fit source changed")
        q.require(archive.read("projections/ordered-fit-ports.exit") == b"0\n",
                  "original native execution did not complete")
        native_report = archive.read("projections/ordered-fit-ports.stdout")
store = root / FIT.STORE
report, = store.glob("REPORT-*.json")
q.require(report.read_bytes() + b"\n" == native_report, "original native report bytes differ")
q.require(json.loads(native_report)["descriptor"]["scientific_units_completed"] == 2,
          "exact two independently checked model-family cases")
rows.verify_chain(store)
fits = 0
for unit in rows.read(store / "SCHEDULE.json")["units"]:
    raw = rows.read(store / (unit["record_prefix"] + "CANDIDATE.json"))
    y = [q.bits(x) for x in raw["outputs"][0]["descriptor"]["value_bits"]]
    model = raw["invocation"]["descriptor"]["task"]["generator_parameters"]["row_model"]
    gaussian = model == "1/1"
    results = {}
    for path in store.glob(unit["record_prefix"] + "CONSUMER-*-CANDIDATE.json"):
        record = rows.envelope(path)
        data = record["descriptor"]
        commit = rows.envelope(path.with_name(path.name.replace("CANDIDATE", "COMMIT")))
        q.require(commit["descriptor"]["payload"]["identity"] == record["identity"]
                  and commit["descriptor"]["payload"]["sha256"] == q.sha(path.read_bytes()),
                  "wrong original receipt binding")
        results[data["task"]["name"]] = (data, commit)
    for name in ("full", "restricted"):
        full = name == "full"
        fitted, _ = results[name]
        point, point_commit = results[name + "_point"]
        errors, _ = results[name + "_model_se"]
        fit_values = fitted["result"]["value"]["coefficients"]
        vector = point["result"]["value"]
        se = errors["result"]["value"]
        targets = point["task"]["type"]
        q.require(vector["kind"] == "vector" and vector["value_bits"] == [term["bits"] for term in fit_values],
                  "wrong ordered committed coefficient vector")
        expected, expected_se = FIT.independent_fit(y, gaussian, full)
        q.require(all(FIT.close(q.bits(x), ref) for x, ref in zip(vector["value_bits"], expected, strict=True)),
                  "incorrect independent coefficient vector")
        q.require(se == {
            "kind": "registered_coefficient_standard_errors",
            "coordinates": [{key: term[key] for key in ("coordinate", "estimated", "se_bits")}
                            for term in fit_values],
        }, "statistical SE carrier changed estimated or fixed coordinates")
        for index, coordinate in enumerate(se["coordinates"]):
            if full or index == 0:
                q.require(coordinate["estimated"] and FIT.close(q.bits(coordinate["se_bits"]), expected_se),
                          "wrong independent statistical SE")
            else:
                q.require(not coordinate["estimated"] and coordinate["se_bits"] is None
                          and vector["value_bits"][1] == "0000000000000000",
                          "structurally fixed slope has an estimated standard error")
        provenance = [item["descriptor"]["provenance"]["identity"] for item in errors["inputs"]]
        _, fit_commit = results[name]
        q.require(fit_commit["identity"] in provenance and point_commit["identity"] in provenance
                  and targets["shape"] == [2], "SE lacks exact original fit or estimate association")
        fits += 1
q.require(fits == 4, "ordered projections did not reuse the four original fit receipts")

for label, before, after, code in [
    ("scalar-as-vector", "coefficients(full)\n", 'coefficient_coordinate(full, "slope")\n', "ESTIMATE_CARRIER"),
    ("other-fit-se", "model_standard_errors(full)\n", "model_standard_errors(restricted)\n", "FIT_SE_ASSOCIATION"),
    ("wrong-coordinate-order", "vector([beta0, beta1])", "vector([beta1, beta0])", "TARGET_COORDINATES"),
]:
    q.require(before in base, "specified refusal did not change the fixture")
    negative = evidence / (label + ".sl")
    negative.write_text(base.replace(before, after, 1))
    result = q.cli(binary, evidence, "check", str(negative), name=label)
    q.refusal(result, code, 3)

for label, path in [
    ("original-a3", "qualification/a3-r1/A3_RegressionAndCountModel.siml"),
    ("original-a4", "qualification/a4/A4_StatisticalInference.siml"),
]:
    source = Path(path).resolve()
    result = q.cli(binary, evidence, "check", str(source), name=label)
    q.require(result.returncode in (3, 4) and json.loads(result.stderr)["code"] != "TARGET_PROFILE",
              "remaining original evaluation or inference blocker must be explicit")

print(f"Ordered fit projection qualification PASS {q.CHECKS} assertions across two units, with four native fits")
