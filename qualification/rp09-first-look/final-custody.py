"""Finish the RP09 archive integrity check after the successful native report verification."""
import sys
from pathlib import Path

from custody import load_json, sha, single, verify_boundary, write_json


def check(execution, anchor, issued, out):
    boundary_path = anchor / "FIRST_LOOK_BOUNDARY.json"
    expected_anchor = "a10b78405915fe78e0a9facf688b9be4a8b7ffa1770b459a6ebb8620b36b3d62"
    assert sha(boundary_path) == expected_anchor
    assert sha(issued / "FIRST_LOOK_BOUNDARY.json") == expected_anchor
    assert (issued / "VERIFICATION_PASS").read_text().strip() == "RP09 ANCHORED RESTORE AND PUBLIC REPORT PASS"
    assert "4090 assertions. Zero scientific work." in (issued / "anchored-rp09-linux.log").read_text()
    boundary = load_json(boundary_path)
    inventory = verify_boundary(execution,boundary)
    header = load_json(issued / "external-custody-verification.json")
    assert len(inventory) == header["entries"] == 2002
    assert sum(x["bytes"] for x in inventory) == header["bytes"]
    assert header["anchor_sha256"] == expected_anchor
    assert [row["control"] for row in header["refusals"]] == [
        "missing final event","rollback two events","corrupt terminal event"]
    report = single(issued / "public-report-verification.tsv")
    assert report["verified"] == "TRUE" and report["scientific_work"] == "0"
    assert report["restored_sequence"] == boundary["look"]["sequence"]
    assert report["restored_tip"] == boundary["look"]["tip"]
    public = issued / "rp09-first-look-public.rds"
    assert sha(public) == report["sha256"] and public.stat().st_size == int(report["bytes"])
    write_json(out / "POST_VERIFICATION_CUSTODY.json", {
        "result":"PASS", "production_commit":boundary["production_commit"], "package_tree":boundary["package_tree"],
        "original_run":boundary["execution_run"], "original_head":boundary["execution_commit"],
        "external_anchor":expected_anchor, "verified_native_report":report,
        "scientific_attempts_in_this_check":0, "scientific_replays_in_this_check":0,
        "store_files_reauthenticated":len(inventory), "store_bytes_reauthenticated":header["bytes"],
        "original_negative_controls":header["refusals"],
    })
    print("RP09 FINAL READ-ONLY CUSTODY PASS. Original external anchor, all 2002 store files, native report and three refusal controls verified. Zero scientific work.")


if __name__ == "__main__":
    check(*(Path(x) for x in sys.argv[1:]))
