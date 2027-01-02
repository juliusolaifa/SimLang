"""Read-only original A3/A4 row-law and immutable stream verification."""
from fractions import Fraction
from itertools import product
import struct


def verify_registered_rows(q, rows, store, source_plan, seed):
    schedule = rows.read(store / "SCHEDULE.json")
    scenarios = source_plan["scientific"]["descriptor"]["scenarios"]
    declared = {(n, model, slope) for n, model, slope in
                product((20,40), (1,2), (Fraction(0), Fraction(1,2)))}
    expected_cases = {}
    for item in scenarios:
        generator = item["generator"]
        expected_cases[item["identity"]] = (generator["count"], int(Fraction(generator["row_model"])),
                                           Fraction(generator["row_slope"]))
    q.require(len(expected_cases) == 8 and set(expected_cases.values()) == declared,
              "original eight source scenarios differ")
    roster = [(scenario, replicate) for scenario in sorted(expected_cases) for replicate in range(1,5)]
    total_responses = total_words = 0
    receipts = []
    addresses = set()
    for slot, (unit, expected, start) in enumerate(zip(schedule["units"], roster, rows.starts(seed, 32), strict=True)):
        scenario, replicate = expected
        n, model, slope = expected_cases[scenario]
        prefix = unit["record_prefix"]
        file = store / (prefix + "CANDIDATE.json")
        candidate = rows.envelope(file)
        original = candidate["descriptor"]
        begin = rows.read(store / (prefix + "BEGIN.json"))
        accepted = rows.read(store / (prefix + "COMMIT.json"))
        reconciliation = rows.read(store / (prefix + "RECONCILIATION.json"))
        q.require(begin["attempt"] == accepted["attempt"]["attempt"] == 1
                  and accepted["payload"]["candidate_identity"] == candidate["identity"]
                  and accepted["payload"]["sha256"] == q.sha(file.read_bytes())
                  and not accepted["attempt"]["unresolved"]
                  and reconciliation["all_executable_unit_tasks_reconciled"],
                  "original generation attempt, commit, or reconciliation changed")
        invocation = original["invocation"]["descriptor"]
        source = invocation["task"]["generator_parameters"]
        exact_task = invocation["task"]["descriptor"]
        packet = original["primitive_packet"]["descriptor"]
        words = n*(1+(model==1))
        q.require((unit["scenario"],unit["replicate"]) == expected
                  and (exact_task["scenario"],exact_task["replicate"]) == expected
                  and original["task_identity"] == unit["generator_task"],
                  "an original unit identity or replicate changed")
        q.require((source["count"],int(Fraction(source["row_model"])),Fraction(source["row_slope"]))
                  == (n,model,slope) and Fraction(source["row_intercept"]) == Fraction(1,2),
                  "original source law parameters differ")
        q.require(packet["slot"] == slot and packet["seed"] == seed and packet["start"] == start
                  and packet["steps"] == packet["budget"] == packet["offset_end"] == words
                  and packet["offset_start"] == 0 and packet["address_token"] not in addresses,
                  "original immutable stream registration differs")
        effect = invocation["task"]["effect"]["descriptor"]
        declared_scenario = next(item["name"] for item in scenarios if item["identity"] == scenario)
        draw = exact_task["logical_node"]
        component = f"5:local|{len(draw.encode())}:{draw}|1:y"
        fields = ("SimLang-I5A-address-v0.1", source_plan["scientific"]["namespace"],
                  declared_scenario, str(replicate), "data", component, "0")
        token = "".join(f"{len(field.encode())}:{field}" for field in fields)
        q.require(effect["capacity"] == 32 and effect["slot"] == slot and effect["budget"] == words
                  and effect["address_token"] == packet["address_token"] == token
                  and effect["cursor_start"] == start and effect["cursor_used"] == 0
                  and packet["complete"] and not packet["production_cursor_ownership"],
                  "independent source-derived allocation address differs")
        addresses.add(packet["address_token"])
        state = start
        primitive = []
        for _ in range(words):
            a,b,c,d,e,f = state
            x = (1403580*b - 810728*a) % rows.MODULI[0]
            y = (527612*f - 1370589*d) % rows.MODULI[1]
            primitive.append((x-y) % rows.MODULI[0] or rows.MODULI[0])
            state = [b,c,x,e,f,y]
        q.require(primitive == packet["numerators"] and state == packet["end"],
                  "primitive numerators or exact final state differ")
        represented_uniforms = [struct.pack(">d",word*q.bits("3df000000d00000b")).hex() for word in primitive]
        q.require(packet["uniform_bits"] == represented_uniforms,"retained primitive-to-uniform representation differs")
        predictor = [-1.0]*(n//2)+[1.0]*(n//2)
        means = [float(Fraction(1,2) + slope*x) for x in predictor]
        q.require(original["primitive_words_consumed"] == words and original["method_invocations"] == 0,
                  "original generating counters differ")
        record, = original["outputs"]
        observed = [q.bits(bit) for bit in record["descriptor"]["value_bits"]]
        q.require(rows.compare(observed, rows.packet_values(primitive, means, model), model),
                  "independent ordered Normal or Poisson response differs")
        receipts.append((unit,observed,predictor,model,slope))
        total_responses += n
        total_words += words
    q.require((len(receipts),total_responses,total_words)==(32,960,1440),
              "original complete study budget differs")
    return receipts
