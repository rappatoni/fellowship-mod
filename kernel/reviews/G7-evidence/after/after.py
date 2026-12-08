"""G7 packet: the two scripts Fellowship cannot finish on the Mini (G6 review, finding 3), run on
the kernel route (the defaults since the cut-over), each in a child process with a time limit
(30 minutes) and a memory limit (8 GB resident; the Mini has 16 GB): seconds, exit status, the
child's peak resident memory as sampled every second.  AI-written (Claude Opus 5.5)."""
import json, os, signal, subprocess, sys, time
LIMIT_S, LIMIT_KB = 1800, 8 * 2**20
out = sys.argv[1]
env = {k: v for k, v in os.environ.items() if k not in ("ACDC_BACKEND", "ACDC_PARSER", "ACDC_TYPECHECK_ROUTE")}
env.update(ACDC_AUDIT="off", ACDC_NO_RENDER="1", ACDC_NO_OPEN="1")


def rss_kb(pid):
    """Resident memory of the process and its children, in KB."""
    ps = subprocess.run(["ps", "-A", "-o", "pid=,ppid=,rss="], capture_output=True, text=True).stdout
    rows = [tuple(map(int, line.split())) for line in ps.splitlines() if line.strip()]
    tree, total = {pid}, 0
    for _ in range(3):
        tree |= {p for p, pp, _ in rows if pp in tree}
    return sum(r for p, _, r in rows if p in tree)


with open(out, "w") as f:
    for script in ("eval/tweety/af/_dung_ex3_apx.fspy", "eval/tweety/aspic_random_02.fspy"):
        log = open(out + "." + os.path.basename(script) + ".log", "w")
        start, peak, why = time.time(), 0, None
        child = subprocess.Popen([".venv/bin/acdc", "--script", script], env=env, stdout=log,
                                 stderr=subprocess.STDOUT, start_new_session=True)
        while child.poll() is None:
            peak = max(peak, rss_kb(child.pid))
            if time.time() - start > LIMIT_S:
                why = f"stopped at the time limit, {LIMIT_S} s"
            elif peak > LIMIT_KB:
                why = f"stopped at the memory limit, {LIMIT_KB // 2**20} GB resident"
            if why:
                os.killpg(child.pid, signal.SIGKILL)
                child.wait()
                break
            time.sleep(1)
        row = {"script": script, "route": "kernel (defaults)", "exit": child.returncode, "stopped": why,
               "seconds": round(time.time() - start, 1), "peak_rss_mb": round(peak / 1024, 1)}
        f.write(json.dumps(row) + "\n"); f.flush()
        print(row, flush=True)
