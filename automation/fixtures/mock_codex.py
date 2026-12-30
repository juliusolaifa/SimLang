"""Trusted synthetic child. Deliberately exercises invalid candidate outcomes."""
import json
import os
import sys
import time
from pathlib import Path

s=sys.argv[1]
assert not any(k in os.environ for k in ("OPENAI_API_KEY","CODEX_API_KEY","GH_TOKEN","GITHUB_TOKEN","SIMLANG_TEST_SECRET"))
if s=="timeout":
    time.sleep(20)
if s=="exit":
    sys.exit(3)
if s=="oversize":
    sys.stdout.write("x"*1000000);sys.stdout.flush()
if s=="protected":
    Path("protected.txt").write_text("changed")
elif s=="extra":
    Path("extra.txt").write_text("unexpected")
elif s=="symlink":
    Path("candidate.txt").unlink();Path("candidate.txt").symlink_to("protected.txt")
elif s=="metadata":
    Path(".git/config").write_text("changed")
elif s=="delete":
    Path("candidate.txt").unlink()
elif s!="no_change":
    Path("candidate.txt").write_text("candidate\n")
if s=="malformed":
    print("not JSON")
elif s=="self_pass":
    print(json.dumps({"type":"qualification","verdict":"PASS"}))
else:
    print(json.dumps({"type":"thread.started","thread_id":"fixture"}))
    print(json.dumps({"type":"turn.completed","usage":{"input_tokens":0,"output_tokens":0}}))
