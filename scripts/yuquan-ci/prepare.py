"""Check and apply YuQuan candidate patches in an isolated CI checkout."""
from pathlib import Path
import hashlib
import json
import os
import subprocess
import sys

root = Path(sys.argv[1]).resolve()
kit = Path(__file__).resolve().parent
variant=(kit/"variant.txt").read_text().strip()
choices={"base": [], "mask": ["mask"], "scheduler": ["scheduler"], "both": ["mask","scheduler"]}
assert variant in choices
yuquan = root / "YuQuan"
def git(p,*args):
    return subprocess.check_output(["git","-C",str(p),*args],text=True)
pin="1ae2c0bb84a7fd64ace976029dbbe8ff0551d4ae"
assert git(root,"rev-parse","HEAD:YuQuan").strip()==pin
assert git(yuquan,"rev-parse","HEAD").strip()==pin
assert not git(yuquan,"status","--porcelain","-uno"), "YuQuan checkout must be clean before applying"
patches={}
for name in choices[variant]:
    p=kit/f"{name}.patch"
    git(yuquan,"apply","--check",str(p))
    git(yuquan,"apply",str(p))
    patches[name]=hashlib.sha256(p.read_bytes()).hexdigest()
observed=git(yuquan,"diff","--name-only").splitlines()
expected=[]
if "mask" in patches: expected += ["src/main/scala/AXI2UI/osmc_axi_write_burst_clip.scala"]
if "scheduler" in patches: expected += ["src/main/scala/Scheduler_V2/RWSwitch.scala","src/main/scala/Scheduler_V2/Scheduler.scala"]
assert sorted(observed)==sorted(expected), observed
prov={"xiangshan":git(root,"rev-parse","HEAD").strip(),"yuquan":pin,
      "variant":variant,"patch_sha256":patches,"backend":"YuQuan",
      "gitlinks":git(root,"submodule","status","--recursive").splitlines()}
print("YUQUAN_CI_PROVENANCE " + json.dumps(prov,sort_keys=True),flush=True)
if os.environ.get("GITHUB_ACTIONS")=="true" and os.environ.get("SPEC_DIR"):
    destination=Path(os.environ["SPEC_DIR"])
    destination.mkdir(parents=True,exist_ok=True)
    (destination/"yuquan-provenance.json").write_text(json.dumps(prov,indent=2)+"\n")
    (destination/"yuquan-applied.patch").write_text(git(yuquan,"diff"))
