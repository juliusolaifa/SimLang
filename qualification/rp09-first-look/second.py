"""RP09.2 predecessor authentication, independent audit, and immutable boundary."""
import sys
from collections import Counter
from pathlib import Path
import shutil

from custody import inventory, load_json, rows, sha, single, verify_boundary, write_json
from streams import master, verify_stream_row

PARENT_SHA = "a10b78405915fe78e0a9facf688b9be4a8b7ffa1770b459a6ebb8620b36b3d62"
COUNTERS = dict(attempts=1,units=1,sample_blocks=1,primitives=40,observations=20,students=1,commits=1,contributions=1)


def parent_anchor(path):
    if sha(path) != PARENT_SHA:
        raise ValueError("Accepted predecessor anchor does not match")
    boundary = load_json(path)
    look = boundary["look"]
    if (look["N"],look["K"],look["sequence"],look["status"],look["next_look"]) != ("1000","949","2000","AwaitingLook","2000"):
        raise ValueError("Accepted first-look state changed")
    return boundary


def prefix_check(executed,events):
    path = executed / "predecessor/FIRST_LOOK_BOUNDARY.json"
    parent = parent_anchor(path)
    current = inventory(executed / "live-store",events)
    previous = parent["store_inventory"]
    if len(previous) != 2002 or current[:len(previous)] != previous:
        raise ValueError("First-look store prefix bytes differ")
    proof = executed / "predecessor"
    manifest = proof / "first-look-MANIFEST.sha256"
    if sha(manifest) != parent["execution_manifest_sha256"]:
        raise ValueError("Accepted predecessor execution manifest differs")
    files = dict(line.split("  ",1)[::-1] for line in manifest.read_text().splitlines())
    for inherited,copied in (("first-look.tsv","first-look.tsv"),
                             ("independent-unit-audit.tsv","first-look-membership-rows.tsv")):
        if sha(proof / copied) != files[f"./{inherited}"]:
            raise ValueError("Retained first-look scientific evidence bytes differ")
    return current,parent


def prepare(first,anchor,final,executed):
    path = anchor / "FIRST_LOOK_BOUNDARY.json"
    parent = parent_anchor(path)
    prior = load_json(final / "POST_VERIFICATION_CUSTODY.json")
    if (prior["result"],prior["external_anchor"],prior["store_files_reauthenticated"],
        prior["scientific_attempts_in_this_check"]) != ("PASS",PARENT_SHA,2002,0):
        raise ValueError("Missing accepted independent verification of the predecessor")
    verify_boundary(first,parent)
    shutil.copytree(first / "live-store", executed / "live-store")
    proof = executed / "predecessor"
    proof.mkdir()
    shutil.copyfile(path,proof / path.name)
    shutil.copyfile(first / "MANIFEST.sha256",proof / "first-look-MANIFEST.sha256")
    shutil.copyfile(first / "first-look.tsv",proof / "first-look.tsv")
    shutil.copyfile(first / "independent-unit-audit.tsv",proof / "first-look-membership-rows.tsv")
    shutil.copyfile(final / "POST_VERIFICATION_CUSTODY.json",proof / "POST_VERIFICATION_CUSTODY.json")
    prefix_check(executed,2000)
    print(f"Accepted predecessor {PARENT_SHA}. All 2002 store files verified before restoration.")


def journal(executed, start=1000):
    data = rows(executed / "computation-journal.tsv")
    slot = start - 1
    captured = Counter()
    aggregate = Counter()
    for row in data:
        slot_next = int(row["slot"])
        if slot_next > slot:
            if slot_next != slot+1 or (slot >= start and captured != COUNTERS):
                raise ValueError("Unexpected slot transition in new operation journal")
            slot = slot_next
            captured.clear()
        key = row["counter"]
        count = int(row["increment"])
        if slot_next != slot or slot >= start+1000 or key not in COUNTERS or count != (20 if key == "observations" else 1):
            raise ValueError("Unauthorized operation in new journal")
        aggregate[key] += count
        captured[key] += count
        if int(row["cumulative"]) != aggregate[key] or captured[key] > COUNTERS[key]:
            raise ValueError("Operation count disagrees with cumulative journal")
    if slot != start+999 or captured != COUNTERS or len(data) != 47000:
        raise ValueError("Incomplete new unit operation accounting")
    accounting = single(executed / "computational-accounting.tsv")
    for key,count in COUNTERS.items():
        if aggregate[key] != 1000*count or int(accounting[key]) != aggregate[key]:
            raise ValueError("New work is inconsistent with its scientific budget")
    if any(int(accounting[key]) for key in ("fits","retries","replacements","scientific_replays","forbidden_calls")):
        raise ValueError("Forbidden scientific work in new journal")
    return len(data)


def double_grid(N,K):
    m = N // 1000
    good = []
    for j in range(10001):
        d = 10*K-m*j
        if 1000*(d*d-60*abs(d)) <= 18*m*j*(10000-j):
            good.append(j)
    lo = max(0,min(good)-1)
    hi = min(10000,max(good)+1)
    return lo,hi,hi-lo


def issue(executed,anchor_dir,run,head,artifact,digest):
    current,parent = prefix_check(executed,4000)
    if (executed/"EXECUTION_PASS").read_text().strip() != "RP09 SECOND LOOK NATIVE EXECUTION PASS":
        raise ValueError("No complete authorized second look")
    old_rows = rows(executed / "predecessor/first-look-membership-rows.tsv")
    inputs = rows(executed / "independent-unit-audit.tsv")
    if len(old_rows) != 1000 or len(inputs) != 1000:
        raise ValueError("Coverage cohort does not contain two complete ordered blocks")
    if [int(row["scientific_slot"]) for row in old_rows] != list(range(1000)):
        raise ValueError("Retained coverage rows lack their exact ordinal identities")
    old_k = sum(int(row["membership"]) for row in old_rows)
    initial = master(2026)
    new_k = sum(verify_stream_row(row,slot,initial) for slot,row in enumerate(inputs,1000))
    k = old_k+new_k
    lo,hi,width = double_grid(2000,k)
    plan = single(executed / "plan-identities.tsv")
    look = single(executed / "second-look.tsv")
    fields = ["N","K","lower_tick","upper_tick","width_ticks","retained_K","new_K","sequence"]
    if tuple(int(look[f]) for f in fields) != (2000,k,lo,hi,width,949,new_k,4000) or old_k != 949:
        raise ValueError("Independent cumulative grid or coverage differs")
    if plan != parent["plan"] or look["plan_id"] != plan["plan_id"] or look["binding_id"] != plan["binding_id"]:
        raise ValueError("Second look changed scientific plan or binding")
    if width <= 100 or look["status"]!="AwaitingLook" or look["next_look"]!="3000":
        raise ValueError("Native decision differs from independent registered decision")
    if look["predecessor_tip"] != parent["look"]["tip"]:
        raise ValueError("Second look broke the accepted predecessor event tip")
    journal_count = journal(executed)
    record = {
        "scope":"RP09 original second look; independent continuation boundary; same build",
        "production_commit":parent["production_commit"], "package_tree":parent["package_tree"],
        "predecessor_anchor_sha256":PARENT_SHA, "predecessor_store_files":2002,
        "predecessor_run":parent["execution_run"], "predecessor_artifact":parent["execution_artifact"],
        "execution_run":run,"execution_commit":head,"execution_artifact":artifact,"execution_artifact_digest":digest,
        "execution_manifest_sha256":sha(executed/"MANIFEST.sha256"),"plan":plan,"look":look,
        "look_file":"second-look.tsv","store_inventory":current,
    }
    file = anchor_dir/"SECOND_LOOK_BOUNDARY.json"
    write_json(file,record)
    print(f"RP09.2 INDEPENDENT PASS. 1000 new streams, 40000 numerators, {journal_count} operation entries. N=2000 K={k} ({old_k}+{new_k}), ticks {lo}:{hi}, width {width}. AwaitingLook.")
    print("Independently issued continuation anchor:",sha(file))


def verify(executed,path,output):
    current,parent=prefix_check(executed,4000)
    boundary=load_json(path)
    if boundary["predecessor_anchor_sha256"]!=PARENT_SHA or current!=verify_boundary(executed,boundary):
        raise ValueError("Second-look anchor or retained prefix differs")
    value={"anchor_sha256":sha(path),"predecessor_anchor_sha256":PARENT_SHA,
           "unchanged_predecessor_store_files":len(parent["store_inventory"]),
           "files":len(current),"bytes":sum(row["bytes"] for row in current),
           "registered_look":int(boundary["look"]["N"]),"structural_science_work":0}
    write_json(output,value)


if __name__ == "__main__":
    action,*args=sys.argv[1:]
    if action=="prepare":
        prepare(*(Path(x) for x in args))
    elif action=="prefix":
        files,_=prefix_check(Path(args[0]),int(args[1]))
        print(f"All 2002 predecessor files preserved in {len(files)} authenticated live-store entries.")
    elif action=="issue":
        issue(Path(args[0]),Path(args[1]),*args[2:])
    elif action=="verify":
        verify(*(Path(x) for x in args))
    else:
        raise SystemExit("Unknown RP09.2 custody operation")
