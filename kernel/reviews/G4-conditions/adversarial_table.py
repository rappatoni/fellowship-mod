"""The reviewer certificates through the module and the tool: a markdown table.
    adversarial_table.py BINARY OUT.md [STEMS_FROM_TABLE.md]"""
import subprocess, sys, pathlib, aida_kernel
binary, out = sys.argv[1], sys.argv[2]
certs = sorted(pathlib.Path("kernel/tests/adversarial/terms").glob("*.cert"))
if len(sys.argv) > 3:
    keep = {l.split("|")[1].strip() for l in open(sys.argv[3]) if l.startswith("| ") and not l.startswith("| certificate")}
    certs = [c for c in certs if c.stem in keep]
rows = ["| certificate | expected | aida-kernel check | aida_kernel.check_certificate |", "|---|---|---|---|"]
same = 0
for c in certs:
    exp = next(l[8:] for l in c.read_text().splitlines() if l.startswith("verdict "))
    o = subprocess.run([binary, "check", str(c)], capture_output=True, text=True)
    tool = (o.stdout + o.stderr).strip().split(": ", 1)[1].splitlines()[0]
    try:
        mod = aida_kernel.check_certificate(c.read_text())
    except ValueError as e:
        mod = "FAIL " + str(e)
    same += tool == mod
    rows.append(f"| {c.stem} | {exp} | {tool} | {mod} |")
pathlib.Path(out).write_text("\n".join(rows) + "\n")
print(f"{len(certs)} certificates, {same} with the same report through the module and the tool")
