"""
Verificación independiente de herramienta_E3.R (FIN443, E3 Parte B).
Recalcula las 30 métricas con otra lógica (pandas: merge por vigencia, merge_asof para el dólar y la T-bill,
groupby().shift() para los retornos, numpy.lstsq para la curva, statsmodels para Newey-West, dateutil para
las fechas de cupón) y las compara con resultados_E3.csv.

Uso: python verificar_python.py <carpeta_datos> <RUT> <resultados_E3.csv de la herramienta>
"""
import sys, os
import numpy as np, pandas as pd
from scipy.stats import norm, chi2
from scipy.optimize import brentq
from dateutil.relativedelta import relativedelta

datos, rut, archivo_r = sys.argv[1], sys.argv[2], sys.argv[3]
P = lambda f: os.path.join(datos, f)

# ---------------- cartera
ca = pd.read_csv(P("carteras_E3.csv"), dtype=str)
norm_rut = lambda s: "".join(ch for ch in str(s).upper() if ch.isdigit() or ch == "K")
ca = ca[ca.rut.map(norm_rut) == norm_rut(rut)]
w = dict(zip(ca.id.str.strip().str.upper(), ca.peso.astype(float)))

# ---------------- precios
scl = pd.read_csv(P("precios_SCL.csv"), sep=";", decimal=",", dtype={"ticker": str})
scl["f"] = pd.to_datetime(scl.fecha, format="%d/%m/%Y")
scl = scl.rename(columns={"cierre": "p"})[["f", "ticker", "p", "version"]]
nyc = pd.read_csv(P("precios_NYC.csv"), dtype={"ticker": str})
nyc["f"] = pd.to_datetime(nyc.date, format="%Y-%m-%d")
nyc = nyc.rename(columns={"close": "p"})[["f", "ticker", "p", "version"]]
pr = pd.concat([scl, nyc], ignore_index=True)
dias = np.sort(pr.f.unique())
pr = pr.sort_values(["ticker", "f", "version"]).drop_duplicates(["ticker", "f"], keep="last")

ma = pd.read_csv(P("maestro_emisores.csv"), dtype=str)
ma["desde"] = pd.to_datetime(ma.desde); ma["hasta"] = pd.to_datetime(ma.hasta.replace("9999-12-31", "2262-01-01"))
x = pr.merge(ma[["id", "ticker", "moneda", "desde", "hasta"]], on="ticker")
x = x[(x.f >= x.desde) & (x.f <= x.hasta)]
sal = pd.read_csv(P("salidas_de_bolsa.csv"), sep=";", decimal=",")
sal["ultimo"] = pd.to_datetime(sal.ultimo_dia)
x = x.merge(sal[["id", "ultimo"]], on="id", how="left")
x = x[x.ultimo.isna() | (x.f <= x.ultimo)].copy()

tc = pd.read_csv(P("tipo_cambio.csv"), sep=";", decimal=",")
tc["f"] = pd.to_datetime(tc.fecha, format="%d-%m-%Y"); tc = tc.sort_values("f")[["f", "clp_por_usd"]]
x = pd.merge_asof(x.sort_values("f"), tc, on="f", direction="backward")
x["X"] = np.where(x.moneda == "CLP", x.clp_por_usd, 1.0)

ev = pd.read_csv(P("eventos_corporativos.csv"))
ev["f"] = pd.to_datetime(ev.fecha)
sp = ev[ev.tipo == "SPLIT"].groupby(["ticker", "f"]).valor.prod().rename("k")
dv = ev[ev.tipo == "DIVIDENDO"].groupby(["ticker", "f"]).valor.sum().rename("D")
x = x.merge(sp, left_on=["ticker", "f"], right_index=True, how="left").merge(dv, left_on=["ticker", "f"], right_index=True, how="left")
x["k"] = x.k.fillna(1.0); x["D"] = x.D.fillna(0.0)
x = x.sort_values(["id", "f"])
prev = x.groupby("id").p.shift(1) / x.groupby("id").X.shift(1)
x["rp"] = (x.p * x.k / x.X) / prev - 1
x["rd"] = (x.D / x.X) / prev
x["rt"] = x.rp + x.rd
x = x[x.rt.notna()]

# entrega del retorno final: primer día del fondo > ultimo_dia
didx = pd.DatetimeIndex(dias)
sal["entrega"] = [didx[np.searchsorted(didx.values, u.to_datetime64(), side="right")] if np.searchsorted(didx.values, u.to_datetime64(), side="right") < len(didx) else pd.NaT for u in sal.ultimo]

x["w"] = x.id.map(w).fillna(0.0)
port_p = (x.w * x.rp).groupby(x.f).sum().reindex(didx, fill_value=0.0)
port_d = (x.w * x.rd).groupby(x.f).sum().reindex(didx, fill_value=0.0)
for _, s in sal.iterrows():
    if s.id in w and pd.notna(s.entrega):
        port_p[s.entrega] += w[s.id] * s.retorno_final
port = port_p + port_d
sm = x.groupby("f").rt.sum().reindex(didx, fill_value=0.0); ct = x.groupby("f").rt.count().reindex(didx, fill_value=0)
for _, s in sal.iterrows():
    if pd.notna(s.entrega):
        sm[s.entrega] += s.retorno_final; ct[s.entrega] += 1
mkt = (sm / ct.where(ct > 0)).fillna(0.0)

out = {}
# ---------------- D4
pr4 = pd.read_csv(P("parametros_riesgo.csv"))
a, v, ini = float(pr4.alfa[0]), int(pr4.ventana[0]), pd.Timestamp(pr4.inicio[0])
r = port[port.index >= ini].values; rmk = mkt[mkt.index >= ini].values
L = -r; n = len(L); z = norm.ppf(a)
VH = np.quantile(L, a); out["N_DIAS"] = n; out["RET_ACUM"] = np.prod(1 + r) - 1
out["VAR_HIST"] = VH; out["ES_HIST"] = L[L >= VH].mean()
mu, sd = r.mean(), r.std(ddof=1)
out["VAR_NORMAL"] = -mu + sd * z; out["ES_NORMAL"] = -mu + sd * norm.pdf(z) / (1 - a)
I = np.array([L[t] > np.quantile(L[t - v:t], a) for t in range(v, n)], dtype=int)
out["BT_INCUMPL_HIST"] = I.sum()
def ll(k, nn, p):  # log-verosimilitud binomial con 0 ln 0 = 0
    return (k * np.log(p) if k > 0 else 0.0) + ((nn - k) * np.log(1 - p) if nn - k > 0 else 0.0)
p0 = 1 - a; T = len(I); xx = I.sum()
LRuc = -2 * (ll(xx, T, p0) - ll(xx, T, xx / T)); out["KUPIEC_PVALOR"] = chi2.sf(LRuc, 1)
pairs = list(zip(I[:-1], I[1:]))
n00 = sum(1 for i, j in pairs if i == 0 and j == 0); n01 = sum(1 for i, j in pairs if i == 0 and j == 1)
n10 = sum(1 for i, j in pairs if i == 1 and j == 0); n11 = sum(1 for i, j in pairs if i == 1 and j == 1)
pi01 = n01 / (n00 + n01) if n00 + n01 else 0; pi11 = n11 / (n10 + n11) if n10 + n11 else 0
pi = (n01 + n11) / (n00 + n01 + n10 + n11)
LRind = -2 * (ll(n01 + n11, n00 + n01 + n10 + n11, pi) - (ll(n01, n00 + n01, pi01) + ll(n11, n10 + n11, pi11)))
out["CHRIST_PVALOR_CC"] = chi2.sf(LRuc + LRind, 2)
out["BETA_MERCADO"] = np.cov(r, rmk, ddof=1)[0, 1] / np.var(rmk, ddof=1)

# ---------------- D5
p5 = pd.read_csv(P("parametros_D5.csv"))
fval = pd.Timestamp(p5.fecha_valoracion[0]); ini5 = pd.Timestamp(p5.inicio[0]); v5 = int(p5.ventana[0])
lam5, ga, gb = float(p5["lambda"][0]), float(p5.garch_alfa[0]), float(p5.garch_beta[0])
S0, kput, Tm, H = float(p5.S0[0]), float(p5.k_put[0]), float(p5["T"][0]), int(p5.horizonte_dias[0])
msk = (port_p.index >= ini5) & (port_p.index <= fval)
rpp = port_p[msk].values; rdd = port_d[msk].values; n5 = len(rpp)
q = np.log(1 + rdd[-252:].sum())
s_hist = rpp[-v5:].std(ddof=1) * np.sqrt(252)
v0 = rpp[:v5].var(ddof=1); om = (1 - ga - gb) * v0
g = v0
for t in range(v5 + 1, n5):          # g = varianza del día t+1 (índice base 0)
    g = om + ga * rpp[t - 1] ** 2 + gb * g
g_next = om + ga * rpp[-1] ** 2 + gb * g
VL = v0
s_garch = np.sqrt(252 * np.mean([VL + (ga + gb) ** h * (g_next - VL) for h in range(H)]))

tm = pd.read_csv(P("tasas_mercado.csv"), comment="#")
tm["ord"] = range(len(tm))
tm = tm.sort_values(["instrumento", "version", "ord"]).drop_duplicates("instrumento", keep="last")
tm = tm[tm.estado.str.strip().str.lower() == "ok"].copy()
fac = {"dias": 1 / 365, "meses": 1 / 12, "anos": 1.0}
tm["m"] = tm.plazo * tm.unidad.map(fac)
tm["y"] = np.where(tm.tasa >= 0.25, tm.tasa / 100, tm.tasa)
conv = {"continua": lambda y: y, "efectiva_anual": lambda y: np.log(1 + y), "nominal_semestral": lambda y: 2 * np.log(1 + y / 2)}
tm["z"] = [conv[c](y) for c, y in zip(tm.convencion, tm.y)]
m_, z_ = tm.m.values, tm.z.values
def f1(m, tau): return (1 - np.exp(-m / tau)) / (m / tau)
def X(m, t1, t2): return np.column_stack([np.ones_like(m), f1(m, t1), f1(m, t1) - np.exp(-m / t1), f1(m, t2) - np.exp(-m / t2)])
best = None
for t1 in np.arange(1, 21) * 0.25:
    for t2 in 5.5 + np.arange(0, 30) * 0.5:
        b, *_ = np.linalg.lstsq(X(m_, t1, t2), z_, rcond=None)
        sse = ((z_ - X(m_, t1, t2) @ b) ** 2).sum()
        if best is None or sse < best[0] - 1e-18: best = (sse, b, t1, t2)
_, beta, t1, t2 = best
zc = lambda m: X(np.atleast_1d(np.asarray(m, float)), t1, t2) @ beta
rT = zc(Tm)[0]
K = kput * S0
def bsput(s, Kx=K):
    d1 = (np.log(S0 / Kx) + (rT - q + s * s / 2) * Tm) / (s * np.sqrt(Tm)); d2 = d1 - s * np.sqrt(Tm)
    return Kx * np.exp(-rT * Tm) * norm.cdf(-d2) - S0 * np.exp(-q * Tm) * norm.cdf(-d1), d1
def bscall(s, Kx):
    d1 = (np.log(S0 / Kx) + (rT - q + s * s / 2) * Tm) / (s * np.sqrt(Tm)); d2 = d1 - s * np.sqrt(Tm)
    return S0 * np.exp(-q * Tm) * norm.cdf(d1) - Kx * np.exp(-rT * Tm) * norm.cdf(d2)
put, d1 = bsput(s_garch)
out.update(R_T=rT, Q_DIVIDENDOS=q, SIGMA_HIST=s_hist, BS_PUT=put, PUT_DELTA=-np.exp(-q * Tm) * norm.cdf(-d1))
out["COLLAR_K_CALL"] = brentq(lambda k: bscall(s_garch, k) - put, S0, 50 * S0, xtol=1e-12)
bo = pd.read_csv(P("bonos_fondo.csv")); bo["venc"] = pd.to_datetime(bo.vencimiento)
bo = bo[bo.venc > fval]
flujos = []
for _, b in bo.iterrows():
    paso = 12 // int(b.frecuencia); k = 0
    while True:
        f = b.venc - relativedelta(months=paso * k)
        if f <= fval: break
        c = b.nominal_usd_mm * b.cupon_anual_pct / 100 / b.frecuencia + (b.nominal_usd_mm if k == 0 else 0)
        flujos.append(((f - fval).days / 365, c)); k += 1
tt = np.array([f[0] for f in flujos]); cf = np.array([f[1] for f in flujos])
Vb = lambda h: (cf * np.exp(-(zc(tt) + h) * tt)).sum()
V0, Vp, Vm = Vb(0), Vb(1e-4), Vb(-1e-4)
out.update(VALOR_BONOS=V0, DURACION_MOD=(Vm - Vp) / (2 * V0 * 1e-4), CONVEXIDAD=(Vp + Vm - 2 * V0) / (V0 * 1e-8),
           CAMBIO_SHOCK_REAL=(Vb(float(p5.shock_pb[0]) / 1e4) - V0) / V0)

# ---------------- D6
p6 = pd.read_csv(P("parametros_D6.csv"))
ini6, fin6 = pd.Timestamp(p6.inicio[0]), pd.Timestamp(p6.fin_estimacion[0])
a6, v6, lam6 = float(p6.alfa[0]), int(p6.ventana[0]), float(p6["lambda"][0])
tb = pd.read_csv(P("tbill_3m.csv"), dtype=str)
tb["f"] = pd.to_datetime(tb.DATE, format="%m/%d/%Y")
tb["x"] = pd.to_numeric(tb.DTB3, errors="coerce")
tb = tb.dropna(subset=["x"]).sort_values("f")[["f", "x"]]
d6 = pd.DataFrame({"f": didx[didx >= ini6], "r": port[didx >= ini6].values, "rm": mkt[didx >= ini6].values})
d6 = pd.merge_asof(d6, tb, on="f", direction="backward")
d6["rf"] = d6.x / 100 / 252
e = (d6.r - d6.rf).values; em = (d6.rm - d6.rf).values; isd = (d6.f <= fin6).values
ei, emi = e[isd], em[isd]; n6 = len(ei); Lg = int(np.floor(4 * (n6 / 100) ** (2 / 9)))
import statsmodels.api as smx
m0 = smx.OLS(ei, np.ones(n6)).fit()
m0h = smx.OLS(ei, np.ones(n6)).fit(cov_type="HAC", cov_kwds={"maxlags": Lg, "use_correction": False})
out["T_CLASICO"] = m0.tvalues[0]; out["T_NW"] = m0h.tvalues[0]
Xr = smx.add_constant(emi)
mr = smx.OLS(ei, Xr).fit(cov_type="HAC", cov_kwds={"maxlags": Lg, "use_correction": False})
out["ALFA_ANUAL"] = 252 * mr.params[0]; out["T_ALFA_NW"] = mr.tvalues[0]
r6 = d6.r.values; ri = r6[isd]; s0 = ri.var(ddof=1)
best = None
for aa in np.round(np.arange(1, 31) * 0.01, 2):
    for bb in np.round(0.5 + np.arange(0, 49) * 0.01, 2):
        if aa + bb >= 0.995 - 1e-12: continue
        h = np.empty(n6); h[0] = s0; wv = (1 - aa - bb) * s0
        for t in range(1, n6): h[t] = wv + aa * ri[t - 1] ** 2 + bb * h[t - 1]
        llk = -0.5 * np.sum(np.log(2 * np.pi) + np.log(h) + ri ** 2 / h)
        if best is None or llk > best[0]: best = (llk, aa, bb)
_, GA, GB = best
out["GARCH_ALFA"], out["GARCH_BETA"] = GA, GB
N6 = len(r6); oos = np.where(~isd)[0]
def rec(wv, aa, bb):
    h = np.empty(N6 + 1); h[0] = s0
    for t in range(1, N6 + 1): h[t] = wv + aa * r6[t - 1] ** 2 + bb * h[t - 1]
    return h
hG = rec((1 - GA - GB) * s0, GA, GB); hR = rec(0, 1 - lam6, lam6)
hH = np.array([r6[max(0, t - v6):t].var(ddof=1) for t in oos])
ql = lambda h: np.mean(np.log(h) + r6[oos] ** 2 / h)
Q = [ql(hH), ql(hR[oos]), ql(hG[oos])]
out.update(QLIKE_HIST=Q[0], QLIKE_EWMA=Q[1], QLIKE_GARCH=Q[2], MEJOR_MODELO=int(np.argmin(Q)) + 1)

# ---------------- comparación
R = pd.read_csv(archivo_r).set_index("metrica").valor
malas = 0
print(f"{'metrica':20s} {'herramienta_E3.R':>22s} {'python':>22s} {'dif_rel':>10s}")
for k in R.index:
    a_, b_ = float(R[k]), float(out[k])
    d = abs(a_ - b_) / max(abs(b_), 1e-12)
    ok = d < 1e-8
    malas += not ok
    print(f"{k:20s} {a_:22.12g} {b_:22.12g} {d:10.2e} {'OK' if ok else 'DISTINTA'}")
print(f"\nCoinciden {len(R) - malas} de {len(R)} (tolerancia relativa 1e-8; el profesor usa 1e-4)")
sys.exit(1 if malas else 0)
