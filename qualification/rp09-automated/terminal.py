"""Portable terminal review from an authenticated chain of completed looks."""

from pathlib import Path
import json
import shutil
import zipfile

from controller import require
from custody import load_json, sha
from original import write_register

FIRST = {"id": "18373062657", "run": "53068511055",
         "source": "a8948ad9f2dc57834e090060e386aabf5c816830",
         "sha256": "dbd83317f0d003d46fcfd2135a1c415f5b3a25d1277109003bf852017d7c2d30"}
SECOND = {"id": "18375379103", "run": "53074349751",
          "source": "7234eb67359e6abf1e14d5ae28933c8d6f570521",
          "sha256": "151456217622bb3852ceb24b1aa7659d9827728a273e1be40681e3b617d8d0e6"}


def assemble(root, state, register, fetch, third, report):
    base = "SIMLANG_RP09_AUTOMATED_TERMINAL"
    chosen = root / "terminal-review"
    chain = chosen / "anchors"
    chain.mkdir(parents=True)
    anchors = []
    for index, (pointer, name) in enumerate(((FIRST, "FIRST_LOOK_BOUNDARY.json"),
            (SECOND, "SECOND_LOOK_BOUNDARY.json"), (third, "THIRD_LOOK_BOUNDARY.json")), 1):
        temporary = root / f"historical-{index}"
        fetch(register, pointer, temporary)
        output = chain / f"{index:03d}.json"
        shutil.copyfile(temporary / name, output)
        anchors.append(output)
    for i, stage in enumerate(state["history"], 4):
        temporary = root / f"new-{i}"
        pointer = stage["verification"]["artifact"]
        fetch(register, pointer, temporary)
        path = temporary / "CAMPAIGN_BOUNDARY.json"
        require(sha(path) == stage["boundary"]["anchor"], "Terminal anchor history disagrees")
        output = chain / f"{i:03d}.json"
        shutil.copyfile(path, output)
        anchors.append(output)
    write_register(anchors, chosen / "SIMLANG_RP09_AUTOMATED_LOOK_REGISTER.csv")
    final = load_json(anchors[-1])
    look = final["look"]
    require((report / "TERMINAL_PASS").read_text().strip() == "RP09 TERMINAL NATIVE PUBLIC REPORT PASS",
            "No terminal public-report verification")
    shutil.copyfile(anchors[-1], chosen / "SIMLANG_RP09_TERMINAL_ANCHOR.json")
    export = "SIMLANG_RP09_TERMINAL_PUBLIC_REPORT.rds"
    shutil.copyfile(report / export, chosen / export)
    for name in ("native-audit.log", "native-audit-timing.tsv", "terminal-timing.tsv",
                 "terminal-public-report-anchor.rds", "native-audit-resources.txt", "terminal-postcheck.log"):
        shutil.copyfile(report / name, chosen / name)
    (chosen / "CAMPAIGN_PROGRESS.json").write_text(json.dumps(state, indent=2) + "\n")
    repository = f"https://github.com/{register.repo}/actions/runs"
    lines = [f"# RP09 automated terminal qualification", "",
             f"The selected scenario stopped at {look['N']} units with {look['K']} covered intervals.",
             f"The registered confidence sequence is [{int(look['lower_tick'])/10000:.4f}, "
             f"{int(look['upper_tick'])/10000:.4f}] and the width is {int(look['width_ticks'])/10000:.4f}.",
             f"The registered disposition is `{look['status']}`.", "",
             f"The terminal anchor is `{sha(anchors[-1])}`.",
             f"The verified public report digest is `{sha(chosen/export)}`.",
             f"The terminal native verification covered the complete ordered event chain.",
             f"The other five scenarios remain untouched.", "", "## Original issued evidence", ""]
    for path in anchors:
        entry = load_json(path)
        run = entry["execution_run"]
        article = entry["execution_artifact"]
        lines.append(f"- N = {entry['look']['N']}. [Linux run {run}]({repository}/{run}) · "
                     f"[Execution artifact {article}]({repository}/{run}/artifacts/{article}).")
    (chosen / f"{base}_REPORT.md").write_text("\n".join(lines) + "\n")
    members = sorted(p for p in chosen.rglob("*") if p.is_file())
    manifest = chosen / "MANIFEST.sha256"
    manifest.write_text("".join(f"{sha(p)}  {p.relative_to(chosen).as_posix()}\n" for p in members))
    bundle = root / f"{base}_REVIEW.zip"
    with zipfile.ZipFile(bundle, "w", zipfile.ZIP_DEFLATED) as archive:
        for member in members+[manifest]:
            archive.write(member, member.relative_to(chosen).as_posix())
    with zipfile.ZipFile(bundle) as archive:
        require(archive.testzip() is None, "Terminal archive did not pass its integrity check")
    (root / f"{bundle.name}.sha256").write_text(f"{sha(bundle)}  {bundle.name}\n")
