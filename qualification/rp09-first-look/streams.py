"""Independent integer stream and registered confidence-sequence checks of retained inputs."""
import runpy
import struct
import sys
from pathlib import Path

helper = runpy.run_path(str(Path(__file__).resolve().parents[1] / "a5-pilot/independent.py"))
rows = helper["rows"]
master = helper["master"]
power = helper["apply_power"]
integers = helper["integers"]
M, N = 4294967087, 4294944443
A = ((0,1,0),(0,0,1),(-810728,1403580,0))
B = ((0,1,0),(0,0,1),(-1370589,0,527612))


def verify_stream_row(row,slot,initial):
    assert slot == int(row["scientific_slot"]) == int(row["stream_slot"])
    assert int(row["seed"]) == 2026 and int(row["used"]) == 40
    u = power(A,slot*2**127,initial[:3],M)
    v = power(B,slot*2**127,initial[3:],N)
    assert u+v == integers(row["start"]), (slot,"initial")
    wanted = integers(row["numerators"])
    assert len(wanted) == 40
    for captured in wanted:
        u = u[1:] + ((1403580*u[1]-810728*u[0])%M,)
        v = v[1:] + ((527612*v[2]-1370589*v[0])%N,)
        assert captured == 1+(u[-1]-v[-1]-1)%M, (slot,"primitive")
    assert u+v == integers(row["end"]), (slot,"cursor")
    lower,upper,truth = [struct.unpack(">d",bytes.fromhex(row[key]))[0]
        for key in ("lower_bits","upper_bits","truth_bits")]
    member = lower <= truth <= upper
    assert truth == 0 and member == int(row["membership"])
    return int(member)


def verify(evidence):
    data = rows(evidence / "independent-unit-audit.tsv")
    assert len(data) == 1000
    initial = master(2026)
    observed = 0
    for slot,row in enumerate(data):
        observed += verify_stream_row(row,slot,initial)
    look, = rows(evidence / "first-look.tsv")
    k = observed
    good = []
    for j in range(10001):
        delta = 10*k-j
        if 1000*(delta**2-60*abs(delta)) <= 18*j*(10000-j):
            good.append(j)
    low,high = max(0,min(good)-1),min(10000,max(good)+1)
    assert (1000,k,low,high,high-low) == tuple(int(look[key]) for key in
        ("N","K","lower_tick","upper_tick","width_ticks"))
    assert look["status"] == "AwaitingLook" and look["next_look"] == "2000" and high-low > 100
    print(f"INDEPENDENT STREAM AND GRID PASS. 1000 original streams, 40000 retained numerators, 1000 memberships, N=1000 K={k}, ticks=[{low},{high}], width={high-low}, next=2000.")


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
