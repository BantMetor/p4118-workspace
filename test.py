from pathlib import Path
from random import Random
import subprocess, sys, tempfile

rng = Random(4118)
exe = Path(sys.argv[1]).resolve()
def check(a, ops):
    lines = [f"{len(a)} {len(ops)}", " ".join(map(str, a))]
    answers = []
    for op in ops:
        lines.append(" ".join(map(str, op)))
        l, r = op[1]-1, op[2]
        if op[0] == 1:
            for i in range(l, r):
                a[i] += op[3]
                assert abs(a[i]) <= 2*10**9
        else:
            best = cur = 0
            for v in a[l:r]:
                cur = max(0, cur+v)
                best = max(best, cur)
            answers.append(best)
    path.write_text("\n".join(lines))
    got = list(map(int, subprocess.check_output([exe, path]).split()))
    if got != answers:
        raise AssertionError((lines, got, answers))
    return len(answers)

with tempfile.TemporaryDirectory() as d:
    path = Path(d)/"input.txt"
    total = check([-1], [(2,1,1)])
    total += check([10**9]*300, ([(1,1,300,10**9),(2,1,300)] +
        [(1,1,300,-10**9),(2,1,300)]*4 + [(1,1,300,10**9),(2,1,300)]*3)*20)
    for case in range(500):
        n = rng.randint(1, 250)
        a = [rng.randint(-1000,1000) for _ in range(n)]
        ops = []
        for _ in range(rng.randint(1,450)):
            l,r = sorted([rng.randint(1,n),rng.randint(1,n)])
            if rng.randrange(3)==0:
                l,r = 1,n
            ops.append((1,l,r,rng.randint(-200,200)) if rng.randrange(2) else (2,l,r))
        total += check(a,ops)
    print("502 cases passed,", total, "queries")
