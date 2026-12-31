"""Reconcile exactly the added common-probability rows in static RC1/RC2S."""
from runpy import run_path

def materialize(root, suite, dest):
    previous = run_path(str(root / "a2-r1/versioned_regression.py"))["materialize"]
    previous(root, suite, dest)
    text = dest.read_text(encoding="utf-8")
    inventory = "registry" if suite == "rc1" else "discovery"
    group = '"Q1"' if suite == "rc1" else "'S1'"
    make_key = 'fn("sl_i3_path")' if suite == "rc1" else "key"
    old = ("c(names(scoped),identity_key)" if suite == "rc1" else
           "setdiff(names(discovery),identity_key)")
    new = ("c(names(scoped),identity_key,row_keys)" if suite == "rc1" else
           "setdiff(names(discovery),c(identity_key,row_keys))")
    anchor = f'identity_key <- {make_key}("call","identity")'
    if text.count(old) != 1 or text.count(anchor) != 1:
        raise ValueError("exact inherited inventory guard required")
    added = f'''row_ids <- c("IndependentNormal","IndependentRows","repeat_blocks")
row_keys <- vapply(row_ids,function(n){make_key}("call",n),character(1))
candidate <- fn("sl_c2_catalog")("common_probability")
for(k in row_keys){{
    row <- {inventory}[[k]]
    check({group},identical(row$signature,candidate[[k]])&&
        row$common_probability_expression&&!row$common_method_expression&&!row$dispatch_authorized)
}}
for(n in c("IndependentNormal","IndependentRows","IndependentPoisson")){{
    row <- {inventory}[[{make_key}("call",n)]]
    check({group},identical(row$registered_sampling$ordered_rows,fn("sl_rc2_sampler_profiles")(rows=TRUE)[[n]])&&
        is.null(row$registered_sampling$rc2_represented))
}}'''
    text = text.replace(old, new).replace(anchor, anchor+"\n"+added)
    if suite == "rc1":
        old_sampling = '''for(law in c("Gamma","IndependentPoisson"))
    check("Q1",!length(reg("call",law)$registered_sampling))'''
        current_sampling = '''check("Q1",!length(reg("call","Gamma")$registered_sampling))
check("Q1",identical(names(reg("call","IndependentPoisson")$registered_sampling),"ordered_rows"))'''
        if text.count(old_sampling) != 1:
            raise ValueError("exact RC1 unqualified sampler guard required")
        text = text.replace(old_sampling,current_sampling)
    if suite == "rc2s":
        opening = "open <- which(lines=='```simlang')"
        selected = """open <- which(lines=='```simlang' &
    c(lines[-1L],'')=='density(Uniform(0, 0.5), 0.25)')"""
        if text.count(opening) != 1:
            raise ValueError("exact RC2S reference example selector required")
        text = text.replace(opening, selected)
    dest.write_text(text,encoding="utf-8")
