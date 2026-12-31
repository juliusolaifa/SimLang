"""Adapt only the three historical inventory/document selection assumptions."""
from pathlib import Path
import hashlib

CASES = {
    'rc1': (
        '0ddae63f2bd44ea8e1975fb79de8459620754519a5350720ee5550f833752605',
        'check("Q1",identical(setdiff(names(registry),names(scoped)),names(catalog)))',
        '''identity_key <- fn("sl_i3_path")("call","identity")
check("Q1",identical(setdiff(names(registry),c(names(scoped),identity_key)),names(catalog)))
extra <- registry[[identity_key]]
check("Q1",identical(extra$signature,fn("sl_c2_catalog")("common_probability")[[identity_key]])&&
    extra$common_probability_expression&&!extra$common_method_expression&&!extra$dispatch_authorized)'''),
    'rc2s': (
        '16af4f60e1a5b811496b4613f117d26f480febf9fc24b8fbe42607fa42f63bc7',
        '''check('S1',identical(names(legacy),names(catalog))&&
    identical(names(discovery),c(names(catalog),names(scoped))))''',
        '''identity_key <- key("call","identity")
check('S1',identical(names(legacy),names(catalog))&&
    identical(setdiff(names(discovery),identity_key),c(names(catalog),names(scoped))))
extra <- discovery[[identity_key]]
check('S1',identical(extra$signature,fn("sl_c2_catalog")("common_probability")[[identity_key]])&&
    extra$common_probability_expression&&!extra$common_method_expression&&!extra$dispatch_authorized)'''),
    'rc3': (
        'a68a33892715645f99897e4a1c580a86b29be93dfc4f73b00fc4e872fb95d700',
        'start_doc <- which(reference=="~~~simlang")',
        '''start_doc <- which(reference=="~~~simlang" & c(reference[-1L],"")=="Bias = bias(First.point)")'''),
}

def materialize(root, suite, dest):
    identity, previous, candidate = CASES[suite]
    data = (root / suite / 'verify.R').read_bytes()
    if hashlib.sha256(data).hexdigest() != identity:
        raise ValueError(f'{suite}: historical regression source fingerprint differs')
    text = data.decode('utf-8')
    if text.count(previous) != 1:
        raise ValueError(f'{suite}: exact historical assertion selection missing')
    dest.write_text(text.replace(previous, candidate), encoding='utf-8')
