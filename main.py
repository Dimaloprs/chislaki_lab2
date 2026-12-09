import argparse
import csv
import json
import math
from decimal import Decimal, localcontext
from pathlib import Path

RHO = (math.sqrt(5) - 1) / 2
NAMES = {
    "grid": "Сетка",
    "dichotomy": "Дихотомия",
    "golden": "Золотое сечение",
    "fibonacci": "Фибоначчи",
    "brent": "Брент",
}


class Evaluator:
    def __init__(self, f, a, b, budget=None):
        self.f, self.budget, self.cache = f, budget, {}
        self(a)
        self(b)

    def __call__(self, x):
        if x not in self.cache:
            if self.budget is not None and len(self.cache) >= self.budget:
                raise RuntimeError("Превышен бюджет")
            self.cache[x] = self.f(x)
        return self.cache[x]

    def can_step(self, *xs):
        return (
            self.budget is None
            or len(self.cache) + len(set(xs) - self.cache.keys()) + 1 <= self.budget
        )


def optimize(f, a, b, method, eps=None, budget=None, delta=None, grid_limit=100000):
    assert a < b and (eps is not None or budget is not None)
    assert eps is None or eps > 0
    assert budget is None or budget >= 3
    ev = Evaluator(f, a, b, budget)
    hist = []
    initial = (a, b)
    it = 0
    reason = ""

    def record(old, c, d, fc, fd, kind):
        nonlocal it
        it += 1
        hist.append(
            {
                "k": it,
                "old": list(old),
                "probes": [c, d],
                "values": [fc, fd],
                "new": [a, b],
                "kind": kind,
            }
        )

    def done():
        x = (a + b) / 2
        fx = ev(x)
        return dict(
            method=method,
            x=x,
            fx=fx,
            a=a,
            b=b,
            L=b - a,
            it=it,
            Nf=len(ev.cache),
            reason=reason,
            history=hist,
            initial=initial,
        )

    def precise():
        return eps is not None and b - a <= 2 * eps

    def compare(c, d, kind):
        nonlocal a, b
        fc, fd = ev(c), ev(d)
        old = (a, b)
        if fc <= fd:
            b = d
        else:
            a = c
        record(old, c, d, fc, fd, kind)
        return fc, fd

    if method == "grid":
        n = math.ceil((b - a) / eps) + 2 if eps is not None else budget - 1
        if budget is not None:
            n = min(n, budget - 1)
        n = max(2, n)
        if n + 1 > grid_limit:
            return dict(
                method=method,
                x=None,
                fx=None,
                a=None,
                b=None,
                L=None,
                it=0,
                Nf=None,
                reason="превышен лимит",
                nodes=n,
                history=[],
                initial=initial,
            )
        xs = [a + (b - a) * i / (n - 1) for i in range(n)]
        xs[0] = a
        xs[-1] = b
        vals = [ev(x) for x in xs]
        j = min(range(n), key=vals.__getitem__)
        old = (a, b)
        a, b = xs[max(0, j - 1)], xs[min(n - 1, j + 1)]
        it = 1
        hist.append(
            dict(k=1, old=list(old), probes=xs, values=vals, new=[a, b], kind="grid")
        )
        reason = (
            "точность"
            if precise()
            else ("бюджет" if budget is not None else "округление")
        )
        return done()
    if method == "dichotomy":
        delta = delta if delta is not None else (eps / 4 if eps is not None else 1e-9)
        while not precise():
            mid = (a + b) / 2
            c, d = mid - delta, mid + delta
            if not a < c < d < b:
                reason = "округление / предел δ"
                break
            if not ev.can_step(c, d):
                reason = "бюджет"
                break
            compare(c, d, "dichotomy")
    elif method == "golden":
        c = b - RHO * (b - a)
        d = a + RHO * (b - a)
        while not precise():
            if not a < c < d < b:
                reason = "округление"
                break
            if not ev.can_step(c, d):
                reason = "бюджет"
                break
            fc, fd = compare(c, d, "golden")
            if fc <= fd:
                d = c
                c = b - RHO * (b - a)
            else:
                c = d
                d = a + RHO * (b - a)
    elif method == "fibonacci":
        F = [0, 1, 1]
        if budget is None:
            while F[-1] < (b - a) / (1.9 * eps) or len(F) < 5:
                F.append(F[-1] + F[-2])
        else:
            n = budget - 2
            while len(F) <= n:
                F.append(F[-1] + F[-2])
        m = len(F) - 1
        if m < 4:
            reason = "бюджет"
            return done()
        c = a + F[m - 2] / F[m] * (b - a)
        d = a + F[m - 1] / F[m] * (b - a)
        while m >= 4 and not precise():
            if not a < c < d < b:
                reason = "округление"
                break
            if not ev.can_step(c, d):
                reason = "бюджет"
                break
            fc, fd = compare(c, d, "fibonacci")
            m -= 1
            if fc <= fd:
                d = c
                c = a + F[m - 2] / F[m] * (b - a)
            else:
                c = d
                d = a + F[m - 1] / F[m] * (b - a)
            if m == 3 and not precise():
                known = d if fc <= fd else c
                eta = min(
                    (eps / 10 if eps is not None else (b - a) * 1e-3), (b - a) / 8
                )
                c = known
                d = known + eta
                if not a < c < d < b:
                    reason = "округление"
                    break
                if not ev.can_step(c, d):
                    reason = "бюджет"
                    break
                compare(c, d, "fibonacci-final")
                m -= 1
        if not precise() and not reason:
            reason = "бюджет" if budget is not None else "исчерпан план"
    elif method == "brent":
        x = a + (1 - RHO) * (b - a)
        fx = ev(x)
        w = v = x
        fw = fv = fx
        prev = b - a
        while not precise():
            u = None
            kind = "golden"
            if len({x, w, v}) == 3:
                s = w - x
                t = v - x
                dw = (fw - fx) / s
                dv = (fv - fx) / t
                A = (dv - dw) / (t - s)
                B = dw - A * s
                if A > 0 and math.isfinite(A) and math.isfinite(B):
                    q = x - B / (2 * A)
                    guard = max((eps or 1e-12) / 10, 8 * math.ulp(x))
                    if a + guard < q < b - guard and guard <= abs(q - x) <= prev / 2:
                        u = q
                        kind = "parabolic"
            if u is None:
                u = x + (1 - RHO) * ((b - x) if (b - x) >= (x - a) else (a - x))
            if not a < u < b or u == x:
                reason = "округление"
                break
            if not ev.can_step(u):
                reason = "бюджет"
                break
            fu = ev(u)
            old = (a, b)
            prev = abs(u - x)
            c, d = (u, x) if u < x else (x, u)
            fc, fd = (fu, fx) if u < x else (fx, fu)
            if fc <= fd:
                b = d
            else:
                a = c
            record(old, c, d, fc, fd, kind)
            if fu < fx or (fu == fx and u < x):
                v, fv = w, fw
                w, fw = x, fx
                x, fx = u, fu
            elif w == x or fu <= fw:
                v, fv = w, fw
                w, fw = u, fu
            elif v == x or v == w or fu <= fv:
                v, fv = u, fu
            if it > 10000:
                reason = "лимит итераций"
                break
    else:
        raise ValueError(method)
    if precise():
        reason = "точность"
    if not reason:
        reason = "бюджет" if budget is not None else "округление"
    return done()


C = 0.37
R = 0.4
FUNCS = {
    "f1": (lambda x: x, (-2, -2), -2),
    "f2": (lambda x: -x, (2, 2), -2),
    "f3": (lambda x: (x - C) ** 2, (C, C), 0),
    "f4": (lambda x: abs(x - C), (C, C), 0),
    "f5": (lambda x: (x - C) ** 4, (C, C), 0),
    "f6": (lambda x: max(abs(x - C) - R, 0) ** 2, (C - R, C + R), 0),
    "f0": (lambda x: 1, (-2, 2), 1),
    "edge": (lambda x: (x - 2) ** 2, (2, 2), 0),
    "g": (lambda x: min((x - 1.2) ** 2, (x + 0.8) ** 2 + 0.15), (1.2, 1.2), 0),
}
METHODS = ["grid", "dichotomy", "golden", "fibonacci"]


def evaluate(name, method, a=-2, b=2, eps=None, budget=None, f=None):
    func, (lo, hi), fstar = FUNCS[name]
    res = optimize(f or func, a, b, method, eps, budget)
    res.update(name=name, eps=eps, budget=budget)
    if res["x"] is not None:
        x = res["x"]
        res.update(Ex=max(lo - x, x - hi, 0), Ef=func(x) - fstar)
        assert budget is None or res["Nf"] <= budget
        assert res["reason"] != "точность" or res["L"] <= 2 * eps
    else:
        res.update(Ex=None, Ef=None)
    return res


def run(out):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    out = Path(out)
    out.mkdir(parents=True, exist_ok=True)
    acc = [
        evaluate(f, m, eps=e)
        for f in ["f1", "f2", "f3", "f4", "f5", "f6"]
        for e in [1e-2, 1e-4, 1e-6]
        for m in METHODS
    ]
    extra = [evaluate(f, m, eps=1e-4) for f in ["f0", "edge"] for m in METHODS]
    bud = [
        evaluate(f, m, budget=n)
        for f in ["f3", "f6"]
        for n in [10, 20, 40]
        for m in METHODS
    ]
    non = [evaluate("g", m, a=a, b=2, eps=1e-4) for a in [-2, 0.5] for m in METHODS]
    scale = []
    for f in ["f3", "f5"]:
        orig = FUNCS[f][0]
        base = next(
            r
            for r in acc
            if r["name"] == f and r["method"] == "golden" and r["eps"] == 1e-6
        )
        for A in [1e-12, 1, 1e12]:
            for B in [0, 1e16]:
                r = evaluate(f, "golden", eps=1e-6, f=lambda x: A * orig(x) + B)
                r.update(A=A, B=B, first_diff=None)
                for h, h0 in zip(r["history"], base["history"]):
                    if h["new"] != h0["new"]:
                        c, d = h["probes"]
                        with localcontext() as ctx:
                            ctx.prec = 80
                            exact = [
                                Decimal(str(A))
                                * (Decimal.from_float(t) - Decimal("0.37"))
                                ** (2 if f == "f3" else 4)
                                + Decimal(str(B))
                                for t in (c, d)
                            ]
                        r["first_diff"] = {
                            "k": h["k"],
                            "c": c,
                            "d": d,
                            "float": h["values"],
                            "original": [orig(c), orig(d)],
                            "decimal80": [str(v) for v in exact],
                        }
                        break
                scale.append(r)
    br = [
        evaluate(f, m, eps=e)
        for f in ["f3", "f4", "f5"]
        for e in [1e-4, 1e-6]
        for m in ["golden", "brent"]
    ]
    groups = {
        "accuracy": acc,
        "extra": extra,
        "budget": bud,
        "nonunimodal": non,
        "scale": scale,
        "brent": br,
    }

    for r in acc + extra + bud + br:
        lo, hi = FUNCS[r["name"]][1]
        if r["x"] is not None:
            assert all(
                h["new"][0] <= hi + 1e-14 and h["new"][1] >= lo - 1e-14
                for h in r["history"]
            ), r

    (out / "history.json").write_text(
        json.dumps(groups, ensure_ascii=False), encoding="utf-8"
    )
    simple = {
        k: [{kk: vv for kk, vv in r.items() if kk != "history"} for r in rs]
        for k, rs in groups.items()
    }
    (out / "summary.json").write_text(
        json.dumps(simple, ensure_ascii=False, indent=2), encoding="utf-8"
    )
    for group, rs in simple.items():
        keys = list(dict.fromkeys(k for r in rs for k in r))
        with (out / f"{group}.csv").open("w", encoding="utf-8-sig", newline="") as fo:
            w = csv.DictWriter(fo, fieldnames=keys)
            w.writeheader()
            w.writerows(rs)
    plt.rcParams.update(
        {"font.size": 10, "figure.dpi": 160, "axes.grid": True, "grid.alpha": 0.25}
    )

    def save(name, xlab, ylab, logx=False, logy=False):
        plt.xlabel(xlab)
        plt.ylabel(ylab)
        if logx:
            plt.xscale("log")
        if logy:
            plt.yscale("log")
        plt.legend(fontsize=8)
        plt.tight_layout()
        plt.savefig(out / (name + ".png"))
        plt.close()

    for ratio in [False, True]:
        plt.figure(figsize=(7, 3.7))
        for m in METHODS[1:]:
            r = next(
                r
                for r in acc
                if r["name"] == "f3" and r["eps"] == 1e-6 and r["method"] == m
            )
            ls = [4] + [h["new"][1] - h["new"][0] for h in r["history"]]
            ys = [y / x for x, y in zip(ls, ls[1:])] if ratio else ls
            plt.plot(range(len(ys)), ys, marker=".", label=NAMES[m])
        save(
            "ratios" if ratio else "lengths",
            "Номер шага k",
            "L(k+1)/L(k)" if ratio else "Длина L(k)",
            logy=not ratio,
        )
    for f in ["f3", "f6"]:
        plt.figure(figsize=(7, 3.7))
        for m in METHODS:
            rs = sorted(
                [
                    r
                    for r in acc
                    if r["name"] == f and r["method"] == m and r["Nf"] is not None
                ],
                key=lambda r: r["eps"],
            )
            plt.plot(
                [r["eps"] for r in rs],
                [r["Nf"] for r in rs],
                marker="o",
                label=NAMES[m],
            )
        save("cost_" + f, "Точность εx", "Число обращений Nf", True, True)
        for metric in ["L", "Ex", "Ef"]:
            plt.figure(figsize=(7, 3.7))
            for m in METHODS:
                rs = sorted(
                    [r for r in bud if r["name"] == f and r["method"] == m],
                    key=lambda r: r["Nf"],
                )
                plt.plot(
                    [r["Nf"] for r in rs],
                    [r[metric] for r in rs],
                    marker="o",
                    label=NAMES[m],
                )
            if metric != "L":
                plt.yscale("symlog", linthresh=1e-14)
            save(
                metric + "_" + f,
                "Фактические обращения Nf",
                metric,
                False,
                metric == "L",
            )
    for a in [-2, 0.5]:
        plt.figure(figsize=(7, 3.7))
        xs = [a + (2 - a) * i / 1000 for i in range(1001)]
        plt.plot(xs, [FUNCS["g"][0](x) for x in xs], label="g(x)")
        plt.scatter([1.2], [0], marker="*", s=100, label="Глобальный минимум")
        for r in non:
            if r["initial"][0] == a:
                plt.scatter([r["x"]], [r["fx"]], label=NAMES[r["method"]], s=23)
        save("g_full" if a == -2 else "g_right", "x", "g(x)")
    print("Эксперименты завершены, результаты:", out)
    return groups


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("--out", default="results")
    args = p.parse_args()
    run(args.out)
