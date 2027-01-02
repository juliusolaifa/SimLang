"""Read-only exact Book IV matrix and S4 preliminary classification qualification."""
import argparse, csv, hashlib, json, pathlib, sys
ROOT=pathlib.Path(__file__).resolve().parent
AUTH_BLOB="e825b47593224511ddfc696f6fffa681e3b1b7ee"
COUNT={"IN":3,"CL":20,"SUP":2,"REF":2,"LATER":1}
STATES={"UNRECONCILED","PRIOR_ADOPTION_REVIEW_FULL_ROW","SUPPLIED_ACCEPTANCE_PENDING_RECONCILIATION","REF_DISPOSITION_AUDIT_PENDING","LATER_REFUSAL_AUDIT_PENDING","S3D_SCOPED_ADOPTED_REVIEW_FULL_ROW"}
def read_tsv(path):
    with path.open(encoding="utf-8",newline="") as handle:
        reader=csv.DictReader(handle,delimiter="\t")
        if not reader.fieldnames or len(reader.fieldnames)!=len(set(reader.fieldnames)): raise AssertionError("invalid header")
        result=list(reader)
        if any(None in item or None in item.values() for item in result):raise AssertionError("malformed row")
        return result
def validate(authority,register):
    original=authority.read_bytes()
    blob=hashlib.sha1(b"blob "+str(len(original)).encode()+b"\0"+original).hexdigest()
    assert blob==AUTH_BLOB, "Book IV authority blob changed"
    src,reg=read_tsv(authority),read_tsv(register)
    assert len(src)==len(reg)==28,"incorrect original row count"
    assert set(COUNT)=={r["M1_gate"] for r in src},"unknown gate"
    for code,n in COUNT.items():
        assert sum(r["M1_gate"]==code for r in src)==n,"incorrect Book IV gate count"
    assert len({r["profile"] for r in src})==28,"duplicate Book IV profile"
    assert len({r["row_id"] for r in reg})==28,"duplicate S4 row ID"
    expected=["row_id","profile","book_iv_gate","S4A_reconciliation_state","qualified_scoped_evidence","next_workstream","authority_blob"]
    assert list(reg[0])==expected,"unexpected reconciliation schema"
    evidence={}
    for i,(original,derived) in enumerate(zip(src,reg),1):
        assert derived["row_id"]==f"S4-{i:02d}", "changed authority row order"
        assert derived["profile"]==original["profile"],"changed authority profile"
        assert derived["book_iv_gate"]==original["M1_gate"],"changed original gate"
        assert derived["authority_blob"]==blob,"wrong original authority identity"
        assert derived["S4A_reconciliation_state"] in STATES,"unregistered review state"
        assert derived["next_workstream"] in ("S4B","S4C","S4D","S4E","S4F"),"unknown future workstream"
        expected_state="S3D_SCOPED_ADOPTED_REVIEW_FULL_ROW" if original["profile"] in ("Bounded A3 standalone fitting","Bounded A4 standalone inference") else ""
        if expected_state:
            assert derived["S4A_reconciliation_state"]==expected_state,"lost qualified S3D scope"
            evidence[original["profile"]]=derived["qualified_scoped_evidence"]
        else:assert derived["S4A_reconciliation_state"]!="S3D_SCOPED_ADOPTED_REVIEW_FULL_ROW","invented S3D closure"
        if original["M1_gate"]=="SUP":assert derived["S4A_reconciliation_state"]=="SUPPLIED_ACCEPTANCE_PENDING_RECONCILIATION"
        if original["M1_gate"]=="REF":assert derived["S4A_reconciliation_state"]=="REF_DISPOSITION_AUDIT_PENDING"
        if original["M1_gate"]=="LATER":assert derived["S4A_reconciliation_state"]=="LATER_REFUSAL_AUDIT_PENDING"
    assert evidence=={
        "Bounded A3 standalone fitting":"https://github.com/juliusolaifa/SimLang/actions/runs/53328624889",
        "Bounded A4 standalone inference":"https://github.com/juliusolaifa/SimLang/actions/runs/53328763146",
    },"qualified evidence not bound to original exact scope"
    return {"status":"PASS","scope":"M1-S4A read-only capability reconciliation only","authority_blob":blob,"row_count":28,"gates":COUNT,
            "S3D_scoped_adopted_rows":sorted(evidence),"complete_M1_rows_newly_closed":0,
            "new_original_scientific_dispatch":0,"M1_frozen":False,
            "remaining_row_status":"Requires row-specific independent review and qualification"}
def main():
    p=argparse.ArgumentParser()
    p.add_argument("--evidence",type=pathlib.Path,required=True)
    args=p.parse_args()
    output=validate(ROOT/"BOOK_IV_NATIVE_CAPABILITY_MATRIX_AUTHORITY.tsv",ROOT/"S4_RECONCILIATION.tsv")
    out=args.evidence.resolve();out.mkdir(parents=True,exist_ok=True)
    (out/"S4A_STATUS.json").write_text(json.dumps(output,indent=2)+"\n")
    print("S4A PASS: 28 exact Book IV rows; IN=3 CL=20 SUP=2 REF=2 LATER=1; zero new scientific dispatch")
if __name__=="__main__": main()
