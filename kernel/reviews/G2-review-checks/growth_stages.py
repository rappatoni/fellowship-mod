"""Where the time of the long implication chain goes: each stage alone, median of 3."""
import subprocess, time, statistics, pathlib
K = "/tmp/g2-fable/kernel/target/release/aida-kernel"
def t(args, data):
    ts = []
    for _ in range(3):
        t0 = time.perf_counter(); p = subprocess.run([K, *args], input=data, capture_output=True, text=True); ts.append(time.perf_counter() - t0)
    return statistics.median(ts) * 1000, p.stdout[:40].strip()
for n in (10000, 20000, 40000):
    prop = "A -> " * n + "A\n"
    term = "".join(f"\\x{i}:A." for i in range(1, n + 1)) + "x1\n"
    print(n, "parse prop (command syntax) %.0f ms" % t(["parse", "prop", "--command"], prop)[0],
          "| print prop %.0f ms" % t(["print", "prop"], prop.replace(" ", ""))[0],
          "| parse proof term %.0f ms" % t(["parse", "proof"], term)[0],
          "| print proof term %.0f ms" % t(["print", "proof"], term)[0], flush=True)
