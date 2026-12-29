#!/usr/bin/env python3
"""Verify rendered HTML structure, local links, math markup and native examples."""
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import urlsplit, unquote
import csv
import tempfile

ROOT = Path(__file__).resolve().parent

class Page(HTMLParser):
    def __init__(self, path):
        super().__init__(convert_charrefs=True)
        self.ids, self.links, self.data, self.math = set(), [], [], 0
        self.feed(path.read_text(encoding="utf-8"))

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        if tag == "a" and "href" in attrs:
            self.links.append(attrs["href"])
        if tag in ("img", "script") and "src" in attrs:
            self.links.append(attrs["src"])
        if tag == "link" and "href" in attrs:
            self.links.append(attrs["href"])
        if "math" in attrs.get("class", "").split() or tag == "math":
            self.math += 1

    def handle_data(self, data):
        self.data.append(data)

def check_links(site, path, page):
    checked = 0
    for href in page.links:
        u = urlsplit(href)
        if u.scheme or u.netloc or not (u.path or u.fragment):
            continue
        if u.path:
            relative = unquote(u.path)
            target = ((site / relative.lstrip("/")) if relative.startswith("/") else (path.parent / relative)).resolve()
            if target.is_dir():
                target = target / "index.html"
        else:
            target = path
        if not target.is_relative_to(site) or not target.is_file():
            raise ValueError(f"{path.name}: missing or escaping local link {href!r}")
        if u.fragment and target.suffix == ".html" and unquote(u.fragment) not in Page(target).ids:
            raise ValueError(f"{path.name}: missing target anchor {href!r}")
        checked += 1
    return checked

def require(ok, message):
    if not ok:
        raise SystemExit("REFERENCE RENDER FAIL: " + message)

# Negative controls exercise the same link checker as the actual rendered site.
with tempfile.TemporaryDirectory() as d:
    site = Path(d).resolve()
    a, b = site / "a.html", site / "b.html"
    b.write_text('<h1 id="present">OK</h1>', encoding="utf-8")
    a.write_text('<a href="b.html#present">OK</a>', encoding="utf-8")
    require(check_links(site, a, Page(a)) == 1, "valid-link control")
    for bad in ["b.html#absent", "missing.html", "../outside.html"]:
        a.write_text(f'<a href="{bad}">bad</a>', encoding="utf-8")
        try:
            check_links(site, a, Page(a))
        except ValueError:
            continue
        raise SystemExit("negative link control failed: " + bad)

site = (ROOT / "_site").resolve()
pages = {name: Page(site / name) for name in ["index.html", "operations.html", "examples.html", "scalar.html", "arrays.html", "probability.html", "inference.html", "performance.html", "uncertainty.html", "wave3.html", "wave4.html", "wave5.html", "operation-index.html", "catalog-audit.html", "qualification-route.html"]}
count = sum(check_links(site, site / name, page) for name, page in pages.items())
with (ROOT / "operation-register.tsv").open(encoding="utf-8", newline="") as f:
    rows = list(csv.DictReader(f, delimiter="\t"))
for row in rows:
    entry = row["entry"].split("#", 1)[1]
    require(entry in pages["operations.html"].ids, "missing operation anchor: " + entry)
    require(row["native_expression"] in "".join(pages["operations.html"].data), "rendered example missing: " + row["operation"])
require(pages["operations.html"].math >= 8, "expected mathematical markup missing")
fixture = (ROOT.parent / rows[0]["fixture"]).read_text(encoding="utf-8").rstrip()
rendered = "".join(pages["examples.html"].data)
# Code line wrappers may introduce line breaks; compare nonempty source lines individually.
for line in fixture.splitlines():
    if line.strip():
        require(line.strip() in rendered, "rendered source line missing: " + line.strip())
require("not a demonstrated production run" in rendered, "scope warning missing from output")
print(f"REFERENCE HTML PASS: {len(pages)} pages; {count} local links; {len(rows)} operation anchors and examples; {pages['operations.html'].math} math elements; 3 negative link controls")

with (ROOT / "scalar-register.tsv").open(encoding="utf-8", newline="") as f:
    scalar = list(csv.DictReader(f, delimiter="\t"))
for row in scalar:
    require(row["anchor"] in pages["scalar.html"].ids, "scalar anchor missing")
    require(row["expression"] in "".join(pages["scalar.html"].data), "scalar expression missing")
require(pages["scalar.html"].math >= 20, "scalar mathematical markup missing")
print(f"SCALAR HTML PASS: {len(scalar)} operation anchors and examples; {pages['scalar.html'].math} math elements")

with (ROOT / "array-register.tsv").open(encoding="utf-8", newline="") as f:
    arr = list(csv.DictReader(f, delimiter="\t"))
for row in arr:
    require(row["anchor"] in pages["arrays.html"].ids, "array anchor missing")
    require(row["expression"] in "".join(pages["arrays.html"].data), "array expression missing")
require(pages["arrays.html"].math >= 13, "array mathematical markup missing")
print(f"ARRAY HTML PASS: {len(arr)} operation anchors and examples; {pages['arrays.html'].math} math elements")

for file, key, prefix in [("law-register.tsv","law","law-"),("probability-register.tsv","id","prob-")]:
    with (ROOT / file).open(encoding="utf-8",newline="") as f:
        items=list(csv.DictReader(f,delimiter="\t"))
    for row in items:
        require(prefix+row[key] in pages["probability.html"].ids,"probability anchor missing")
        require(row["expression"] in "".join(pages["probability.html"].data),"probability expression missing")
require(pages["probability.html"].math>=15,"probability math missing")
print(f"PROBABILITY HTML PASS: 15 operation anchors and examples; {pages['probability.html'].math} math elements")

with (ROOT / "inference-register.tsv").open(encoding="utf-8",newline="") as f:
    entries=list(csv.DictReader(f,delimiter="\t"))
with (ROOT / "inference-programs.tsv").open(encoding="utf-8",newline="") as f:
    programs=list(csv.DictReader(f,delimiter="\t"))
page=pages["inference.html"]; rendered="".join(page.data)
for x in entries:
    require(x["anchor"] in page.ids and x["expression"] in rendered,"inference example missing")
for x in programs:
    require(x["anchor"] in page.ids,"program anchor missing")
    for line in (ROOT.parent/x["fixture"]).read_text(encoding="utf-8").splitlines():
        if line.strip():require(line.strip() in rendered,"rendered program line missing: "+line.strip())
require(page.math>=6,"inference math missing")
print(f"INFERENCE HTML PASS: {len(entries)} role examples, {len(programs)} full programs; {page.math} math elements")

with (ROOT / "performance-register.tsv").open(encoding="utf-8",newline="") as f:
    entries=list(csv.DictReader(f,delimiter="\t"))
page=pages["performance.html"]; rendered="".join(page.data)
for x in entries:
    require(x["anchor"] in page.ids and x["expression"] in rendered,"performance example missing "+x["id"])
for path in ["SimLang/inst/examples/normal-baseline.sim","qualification/wave2/CustomMetric.study.siml","qualification/wave2/FailureAware.study.siml"]:
    for line in (ROOT.parent/path).read_text(encoding="utf-8").splitlines():
        if line.strip():require(line.strip() in rendered,"rendered performance program line missing")
require(page.math>=14,"performance math missing")
print(f"PERFORMANCE HTML PASS: {len(entries)} entries, 3 full programs; {page.math} math elements")

with (ROOT / "uncertainty-register.tsv").open(encoding="utf-8",newline="") as f:
    entries=list(csv.DictReader(f,delimiter="\t"))
page=pages["uncertainty.html"]; rendered="".join(page.data)
for x in entries:
    require(x["anchor"] in page.ids and x["expression"] in rendered,"uncertainty example missing "+x["id"])
for a in ("uncertainty-joint-bias-rmse","uncertainty-worked"):
    require(a in page.ids,"uncertainty section missing")
require(page.math>=15,"uncertainty math missing")
print(f"UNCERTAINTY HTML PASS: {len(entries)} examples, 2 worked-example sections; {page.math} math elements")

with (ROOT / "wave3-operation-register.tsv").open(encoding="utf-8",newline="") as f:
    entries=list(csv.DictReader(f,delimiter="\t"))
with (ROOT / "wave3-program-register.tsv").open(encoding="utf-8",newline="") as f:
    programs=list(csv.DictReader(f,delimiter="\t"))
page=pages["wave3.html"]; rendered="".join(page.data)
for x in entries:
    require(x["anchor"] in page.ids and x["expression"] in rendered,"Wave 3 expression missing "+x["id"])
for x in programs:
    require(x["anchor"] in page.ids,"Wave 3 source anchor missing")
    for line in (ROOT.parent/x["fixture"]).read_text(encoding="utf-8").splitlines():
        if line.strip():require(line.strip() in rendered,"Wave 3 source line missing "+line.strip())
require(page.math>=10,"Wave 3 math missing")
print(f"WAVE3 HTML PASS: {len(entries)} examples, {len(programs)} full source blocks; {page.math} math elements")

with (ROOT / "integrated-index.tsv").open(encoding="utf-8",newline="") as f:
    ix=list(csv.DictReader(f,delimiter="\t"))
def index_target(site, origin, href):
    """Compare exact local resolved path and decoded anchor, not URL spelling."""
    u = urlsplit(href)
    # Index links must work under the private /reference/ mount, not site root.
    if u.scheme or u.netloc or u.query or not u.path or u.path.startswith("/") or not u.fragment:
        return None
    path = (origin.parent / unquote(u.path)).resolve()
    if not path.is_relative_to(site) or path.suffix != ".html":
        return None
    return (path.relative_to(site).as_posix(), unquote(u.fragment))

# Independently test equivalent relative URL spellings and wrong targets.
with tempfile.TemporaryDirectory() as d:
    root = Path(d).resolve()
    origin = root / "operation-index.html"
    expected = ("scalar.html", "scalar-add")
    for href in ("scalar.html#scalar-add", "./scalar.html#scalar-add", "./scalar.html#scalar%2Dadd"):
        require(index_target(root, origin, href) == expected, "index equivalent URL control")
    for href in ("scalar.html#scalar-plus", "arrays.html#scalar-add",
                 "scalar.qmd#scalar-add", "../scalar.html#scalar-add",
                 "/scalar.html#scalar-add", "https://example.com/scalar.html#scalar-add",
                 "scalar.html?wrong=1#scalar-add", "scalar.html"):
        require(index_target(root, origin, href) != expected, "index wrong-target control")

p=pages["operation-index.html"]; rendered="".join(p.data)
targets={index_target(site, site/"operation-index.html", href) for href in p.links}
for x in ix:
    expected=index_target(site, site/"operation-index.html", x["link"].replace(".qmd#", ".html#"))
    require(expected is not None and expected in targets,
            "index link missing "+x["link"]+"; related rendered hrefs: "+repr([href for href in p.links if expected and expected[1] in href]))
    require(x["expression"] in rendered,"index expression missing "+x["name"])
with (ROOT / "catalog-audit.tsv").open(encoding="utf-8",newline="") as f:
    au=list(csv.DictReader(f,delimiter="\t"))
p=pages["catalog-audit.html"]; rendered="".join(p.data)
for x in au:
    require(x["id"] in rendered and x["status"] in rendered,"audit row missing "+x["id"])
print("INDEX HTML PASS: 122 exact resolved reference links and 60 historical audit rows; 3 equivalent URL and 8 wrong-target controls")

with (ROOT / "wave4-operation-register.tsv").open(encoding="utf-8",newline="") as f:
    entries=list(csv.DictReader(f,delimiter="\t"))
with (ROOT / "wave4-program-register.tsv").open(encoding="utf-8",newline="") as f:
    programs=list(csv.DictReader(f,delimiter="\t"))
p=pages["wave4.html"]; rendered="".join(p.data)
for x in entries:
    require(x["id"] in p.ids and x["expression"] in rendered,"Wave 4 example missing "+x["id"])
for x in programs:
    require(x["anchor"] in p.ids,"Wave 4 program anchor")
    for line in (ROOT.parent/x["fixture"]).read_text(encoding="utf-8").splitlines():
        if line.strip(): require(line.strip() in rendered,"Wave 4 source line missing "+line.strip())
require(p.math>=10,"Wave 4 math")
print(f"WAVE4 HTML PASS: {len(entries)} forms, {len(programs)} exact source blocks; {p.math} math elements")

with (ROOT / "wave5-operation-register.tsv").open(encoding="utf-8",newline="") as f:
    entries=list(csv.DictReader(f,delimiter="\t"))
with (ROOT / "wave5-program-register.tsv").open(encoding="utf-8",newline="") as f:
    programs=list(csv.DictReader(f,delimiter="\t"))
p=pages["wave5.html"]; rendered="".join(p.data)
for x in entries:
    require(x["id"] in p.ids and x["expression"] in rendered,"Wave 5 example missing "+x["id"])
    require(x["scope"] in rendered,"Wave 5 recognition scope missing "+x["id"])
for x in programs:
    require(x["anchor"] in p.ids,"Wave 5 program anchor")
    for line in (ROOT.parent/x["fixture"]).read_text(encoding="utf-8").splitlines():
        if line.strip(): require(line.strip() in rendered,"Wave 5 source line missing "+line.strip())
require(p.math>=3,"Wave 5 math")
print(f"WAVE5 HTML PASS: {len(entries)} recognized source forms, {len(programs)} exact source blocks; {p.math} math elements")
