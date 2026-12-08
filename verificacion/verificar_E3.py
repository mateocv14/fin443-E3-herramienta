"""Reimplementación independiente en Python de las 30 métricas del E3.
Escrita desde los enunciados del D4, D5 y D6 (no traduce el código R).
Uso: python verificar_E3.py <carpeta_datos> <RUT> <salida.csv>
"""
import sys, math
import numpy as np, pandas as pd
from scipy.stats import norm, chi2
from scipy.optimize import brentq

datos, RUT, salida = sys.argv[1], sys.argv[2], sys.argv[3]
P = lambda f: f"{datos}/{f}"

# ---------------- Lector D4 ----------------
scl = pd.read_csv(P("precios_SCL.csv"), sep=";", decimal=",", dtype={"fecha": str, "ticker": str})
scl = scl.rename(columns={"fecha": "f", "ticker": "tk", "cierre": "px", "version": "ver"})
scl["f"] = pd.to_datetime(scl["f"], format="%d/%m/%Y"); scl["scl"] = True
nyc = pd.read_csv(P("precios_NYC.csv"), dtype={"date": str, "ticker": str})
nyc = nyc.rename(columns={"date": "f", "ticker": "tk", "close": "px", "version": "ver"})
nyc["f"] = pd.to_datetime(nyc["f"], format="%Y-%m-%d"); nyc["scl"] = False
pr = pd.concat([scl[["f", "tk", "px", "ver", "scl"]], nyc[["f", "tk", "px", "ver", "scl"]]], ignore_index=True)
dias = np.sort(pr["f"].unique())                                  # regla 1
pr = pr.sort_values(["tk", "f", "ver"]).drop_duplicates(["tk", "f"], keep="last")   # regla 2

mae = pd.read_csv(P("maestro_emisores.csv"), dtype=str)
mae["desde"] = pd.to_datetime(mae["desde"]); mae["hasta"] = pd.to_datetime(mae["hasta"].str.replace("9999-12-31", "2262-04-01"))

def asignar(df, col_tk="tk", col_f="f"):
    m = df.merge(mae[["id", "ticker", "desde", "hasta"]], left_on=col_tk, right_on="ticker", how="left")
    m = m[(m[col_f] >= m["desde"]) & (m[col_f] <= m["hasta"])]
    return m.drop(columns=["ticker", "desde", "hasta"])

pr = asignar(pr)                                                  # regla 3
sal = pd.read_csv(P("salidas_de_bolsa.csv"), sep=";", decimal=",", dtype={"id": str})
sal["ultimo_dia"] = pd.to_datetime(sal["ultimo_dia"])
pr = pr.merge(sal[["id", "ultimo_dia"]], on="id", how="left")
pr = pr[~(pr["ultimo_dia"].notna() & (pr["f"] > pr["ultimo_dia"]))].drop(columns="ultimo_dia")   # regla 4

tc = pd.read_csv(P("tipo_cambio.csv"), sep=";", decimal=",", dtype={"fecha": str})
tc["fecha"] = pd.to_datetime(tc["fecha"], format="%d-%m-%Y"); tc = tc.sort_values("fecha")
tc_s = pd.Series(tc.iloc[:, 1].values, index=tc["fecha"])
def X_de(fechas):
    idx = tc_s.index.searchsorted(fechas, side="right") - 1
    return tc_s.values[idx]

ev = pd.read_csv(P("eventos_corporativos.csv"), dtype={"ticker": str, "fecha": str})
ev["fecha"] = pd.to_datetime(ev["fecha"])
ev = asignar(ev, "ticker", "fecha")
spl = ev[ev["tipo"] == "SPLIT"].groupby(["id", "fecha"])["valor"].prod().rename("k")
div = ev[ev["tipo"] == "DIVIDENDO"].groupby(["id", "fecha"])["valor"].sum().rename("D")

pr = pr.sort_values(["id", "f"]).reset_index(drop=True)
pr = pr.join(spl, on=["id", "f"]).join(div, on=["id", "f"])
pr["k"] = pr["k"].fillna(1.0); pr["D"] = pr["D"].fillna(0.0)
pr["X"] = np.where(pr["scl"], X_de(pr["f"].values), 1.0)
prev_px = pr.groupby("id")["px"].shift(1); prev_X = pr.groupby("id")["X"].shift(1)
den = prev_px / prev_X
pr["r"] = (pr["px"] * pr["k"] + pr["D"]) / pr["X"] / den - 1            # regla 6, total
pr["rp"] = (pr["px"] * pr["k"]) / pr["X"] / den - 1                    # de precio (D5)
pr["rd"] = (pr["D"] / pr["X"]) / den                                    # parte de dividendos (D5)
pr = pr[pr["r"].notna()]

dia_ix = pd.Index(dias)
# retorno final de las salidas: primer día del fondo después de ultimo_dia
pos = np.searchsorted(dias, sal["ultimo_dia"].values, side="right")
fin = pd.DataFrame({"id": sal["id"], "f": [dias[p] if p < len(dias) else pd.NaT for p in pos],
                    "r": sal["retorno_final"]}).dropna()

def panel(col, ids):
    sub = pr[pr["id"].isin(ids)]
    M = sub.pivot(index="f", columns="id", values=col).reindex(dias)
    if col in ("r", "rp"):
        for _, row in fin[fin["id"].isin(ids)].iterrows():
            M.loc[row["f"], row["id"]] = row["r"]
    return M.reindex(columns=ids).fillna(0.0)

cart = pd.read_csv(P("carteras_E3.csv"), dtype=str)
cart = cart[cart["rut"].str.replace(".", "", regex=False).str.upper() == RUT.replace(".", "").upper()]
ids = list(cart["id"]); w = cart["peso"].astype(float).values
R = panel("r", ids) @ w; RP = panel("rp", ids) @ w; RD = panel("rd", ids) @ w

# índice de mercado: promedio de los que tienen retorno ese día + retornos finales
allr = pd.concat([pr[["f", "r"]], fin[["f", "r"]]])
mk = allr.groupby("f")["r"].mean().reindex(dias).fillna(0.0)

par = pd.read_csv(P("parametros_riesgo.csv")).iloc[0]
A = float(par["alfa"]); v = int(par["ventana"]); ini = pd.Timestamp(par["inicio"]); z = norm.ppf(A)
sel = R.index >= ini
r = R[sel].values; L = -r; rm = mk[sel].values; n = len(r)
out = {}
out["N_DIAS"] = n
out["RET_ACUM"] = np.prod(1 + r) - 1
var_h = np.quantile(L, A); out["VAR_HIST"] = var_h; out["ES_HIST"] = L[L >= var_h].mean()
m, s = r.mean(), r.std(ddof=1)
out["VAR_NORMAL"] = -m + s * z; out["ES_NORMAL"] = -m + s * norm.pdf(z) / (1 - A)
inc = []
for t in range(v, n):
    vh = np.quantile(L[t - v:t], A); inc.append(L[t] > vh)
inc = np.array(inc, dtype=int); T = len(inc); N = inc.sum(); p = 1 - A
def ll(x, q): return 0.0 if x == 0 else x * math.log(q)
lr_uc = -2 * (ll(T - N, 1 - p) + ll(N, p) - ll(T - N, 1 - N / T) - ll(N, N / T))
n00 = n01 = n10 = n11 = 0
for a, b in zip(inc[:-1], inc[1:]):
    if a == 0 and b == 0: n00 += 1
    elif a == 0 and b == 1: n01 += 1
    elif a == 1 and b == 0: n10 += 1
    else: n11 += 1
p01 = n01 / (n00 + n01) if n00 + n01 else 0; p11 = n11 / (n10 + n11) if n10 + n11 else 0
pi = (n01 + n11) / (n00 + n01 + n10 + n11)
lr_ind = -2 * (ll(n00 + n10, 1 - pi) + ll(n01 + n11, pi) - ll(n00, 1 - p01) - ll(n01, p01) - ll(n10, 1 - p11) - ll(n11, p11))
out["BT_INCUMPL_HIST"] = N; out["KUPIEC_PVALOR"] = chi2.sf(lr_uc, 1)
out["CHRIST_PVALOR_CC"] = chi2.sf(lr_uc + lr_ind, 2)
out["BETA_MERCADO"] = np.cov(r, rm, ddof=1)[0, 1] / np.var(rm, ddof=1)

# ---------------- D5 ----------------
p5 = pd.read_csv(P("parametros_D5.csv")).iloc[0]
fv = pd.Timestamp(p5["fecha_valoracion"]); T5 = float(p5["T"]); S0 = float(p5["S0"]); K = float(p5["k_put"]) * S0
lin = [l for l in open(P("tasas_mercado.csv"), encoding="utf-8").read().splitlines() if not l.startswith("#") and l.strip()]
from io import StringIO
ta = pd.read_csv(StringIO("\n".join(lin)))
ta = ta.loc[ta.groupby(["instrumento", "plazo", "unidad"])["version"].idxmax()]
ta = ta[ta["estado"].str.strip().str.lower() == "ok"]
u = ta["unidad"].str.lower().str.strip()
mat = np.where(u.str.startswith("d"), ta["plazo"] / 365, np.where(u.str.startswith("m"), ta["plazo"] / 12, ta["plazo"]))
y = np.where(ta["tasa"] > 1, ta["tasa"] / 100, ta["tasa"])
cv = ta["convencion"].str.lower()
zc = np.where(cv.str.startswith("cont"), y, np.where(cv.str.startswith("efec"), np.log1p(y), 2 * np.log1p(y / 2)))
def f1(mm, tau): return (1 - np.exp(-mm / tau)) / (mm / tau)
def base(mm, t1, t2):
    return np.column_stack([np.ones_like(mm), f1(mm, t1), f1(mm, t1) - np.exp(-mm / t1), f1(mm, t2) - np.exp(-mm / t2)])
best = None
for t1 in np.arange(0.25, 5.0001, 0.25):
    for t2 in np.arange(5.5, 20.0001, 0.5):
        Xb = base(mat, t1, t2); b, *_ = np.linalg.lstsq(Xb, zc, rcond=None); sse = ((zc - Xb @ b) ** 2).sum()
        if best is None or sse < best[0] - 1e-18: best = (sse, b, t1, t2)
_, B, t1, t2 = best
zf = lambda mm: base(np.atleast_1d(np.asarray(mm, float)), t1, t2) @ B
rr = float(zf(T5)[0]); out["R_T"] = rr
s5 = (RP.index >= pd.Timestamp(p5["inicio"])) & (RP.index <= fv)
rp5 = RP[s5].values; rd5 = RD[s5].values; v5 = int(p5["ventana"]); lam5 = float(p5["lambda"])
q = math.log(1 + rd5[-252:].sum()); out["Q_DIVIDENDOS"] = q
sig = rp5[-v5:].std(ddof=1) * math.sqrt(252); out["SIGMA_HIST"] = sig
a5, b5 = float(p5["garch_alfa"]), float(p5["garch_beta"])
s2 = rp5[:v5].var(ddof=1); om = (1 - a5 - b5) * s2; g = s2
for t in range(v5, len(rp5)):      # σ² del día t+1 con r_t
    g = om + a5 * rp5[t] ** 2 + b5 * g
H = int(p5["horizonte_dias"]); sbar = om / (1 - a5 - b5)
fc = [sbar + (a5 + b5) ** k * (g - sbar) for k in range(H)]
sigG = math.sqrt(np.mean(fc) * 252)
def bs(S, K, r_, q_, s_, T_, tipo):
    d1 = (math.log(S / K) + (r_ - q_ + s_ ** 2 / 2) * T_) / (s_ * math.sqrt(T_)); d2 = d1 - s_ * math.sqrt(T_)
    if tipo == "p": return K * math.exp(-r_ * T_) * norm.cdf(-d2) - S * math.exp(-q_ * T_) * norm.cdf(-d1), -math.exp(-q_ * T_) * norm.cdf(-d1)
    return S * math.exp(-q_ * T_) * norm.cdf(d1) - K * math.exp(-r_ * T_) * norm.cdf(d2), None
put, delta = bs(S0, K, rr, q, sigG, T5, "p")
out["BS_PUT"] = put; out["PUT_DELTA"] = delta
out["COLLAR_K_CALL"] = brentq(lambda kc: bs(S0, kc, rr, q, sigG, T5, "c")[0] - put, S0 * 1.000001, S0 * 5)
bo = pd.read_csv(P("bonos_fondo.csv")); bo["vencimiento"] = pd.to_datetime(bo["vencimiento"])
bo = bo[bo["vencimiento"] > fv]
flujos = []
for _, b_ in bo.iterrows():
    paso = int(12 / b_["frecuencia"]); c = b_["nominal_usd_mm"] * b_["cupon_anual_pct"] / 100 / b_["frecuencia"]
    k_ = 0
    while True:
        d = b_["vencimiento"] - pd.DateOffset(months=paso * k_)
        if d <= fv: break
        flujos.append(((d - fv).days / 365, c + (b_["nominal_usd_mm"] if k_ == 0 else 0))); k_ += 1
tt = np.array([f[0] for f in flujos]); cf = np.array([f[1] for f in flujos]); zt = zf(tt)
Vf = lambda h: (cf * np.exp(-(zt + h) * tt)).sum()
V0 = Vf(0); h = 1e-4
out["VALOR_BONOS"] = V0
out["DURACION_MOD"] = (Vf(-h) - Vf(h)) / (2 * V0 * h)
out["CONVEXIDAD"] = (Vf(h) + Vf(-h) - 2 * V0) / (V0 * h * h)
out["CAMBIO_SHOCK_REAL"] = Vf(float(p5["shock_pb"]) / 1e4) / V0 - 1

# ---------------- D6 ----------------
p6 = pd.read_csv(P("parametros_D6.csv")).iloc[0]
tb = pd.read_csv(P("tbill_3m.csv"), dtype=str)
tb["f"] = pd.to_datetime(tb["DATE"], format="%m/%d/%Y")
tb["v"] = pd.to_numeric(tb["DTB3"], errors="coerce"); tb = tb.dropna().sort_values("f")
tbs = pd.Series(tb["v"].values, index=tb["f"])
s6 = R.index >= pd.Timestamp(p6["inicio"])
fechas6 = R.index[s6]; r6 = R[s6].values; m6 = mk[s6].values
ix = tbs.index.searchsorted(fechas6, side="right") - 1
rf = tbs.values[ix] / 100 / 252
e = r6 - rf; em = m6 - rf
IS = fechas6 <= pd.Timestamp(p6["fin_estimacion"]); n6 = IS.sum()
eI, emI, rI = e[IS], em[IS], r6[IS]
eb = eI.mean(); out["T_CLASICO"] = eb / (eI.std(ddof=1) / math.sqrt(n6))
Lg = int(math.floor(4 * (n6 / 100) ** (2 / 9)))
def gam(x, j): xc = x - x.mean(); return (xc[j:] * xc[:len(x) - j]).sum() / len(x)
V = gam(eI, 0) + 2 * sum((1 - j / (Lg + 1)) * gam(eI, j) for j in range(1, Lg + 1))
out["T_NW"] = eb / math.sqrt(V / n6)
Xr = np.column_stack([np.ones(n6), emI]); bb = np.linalg.solve(Xr.T @ Xr, Xr.T @ eI); uu = eI - Xr @ bb
out["ALFA_ANUAL"] = 252 * bb[0]
S = (Xr * (uu ** 2)[:, None]).T @ Xr
for j in range(1, Lg + 1):
    wj = 1 - j / (Lg + 1); A_ = (Xr[j:] * (uu[j:] * uu[:-j])[:, None]).T @ Xr[:-j]; S += wj * (A_ + A_.T)
XtXi = np.linalg.inv(Xr.T @ Xr); Vb = XtXi @ S @ XtXi
out["T_ALFA_NW"] = bb[0] / math.sqrt(Vb[0, 0])
s0 = rI.var(ddof=1)
def loglik(x, w_, a_, b_, s0_):
    s2_ = np.empty(len(x)); s2_[0] = s0_
    for t in range(1, len(x)): s2_[t] = w_ + a_ * x[t - 1] ** 2 + b_ * s2_[t - 1]
    return -0.5 * np.sum(np.log(2 * np.pi) + np.log(s2_) + x ** 2 / s2_), s2_
bestg = None
for a_ in np.round(np.arange(0.01, 0.3001, 0.01), 2):
    for b_ in np.round(np.arange(0.50, 0.9801, 0.01), 2):
        if a_ + b_ >= 0.995 - 1e-12: continue
        l_, _ = loglik(rI, (1 - a_ - b_) * s0, a_, b_, s0)
        if bestg is None or l_ > bestg[0] + 1e-12: bestg = (l_, a_, b_)
_, ga, gb = bestg; out["GARCH_ALFA"] = ga; out["GARCH_BETA"] = gb
lam6 = float(p6["lambda"]); v6 = int(p6["ventana"])
_, hG = loglik(r6, (1 - ga - gb) * s0, ga, gb, s0)
hR = np.empty(len(r6)); hR[0] = s0
for t in range(1, len(r6)): hR[t] = lam6 * hR[t - 1] + (1 - lam6) * r6[t - 1] ** 2
oos = np.where(~IS)[0]
hH = np.array([r6[t - v6:t].var(ddof=1) for t in oos])
ql = lambda hh, x: np.mean(np.log(hh) + x ** 2 / hh)
qh, qe, qg = ql(hH, r6[oos]), ql(hR[oos], r6[oos]), ql(hG[oos], r6[oos])
out["QLIKE_HIST"] = qh; out["QLIKE_EWMA"] = qe; out["QLIKE_GARCH"] = qg
out["MEJOR_MODELO"] = int(np.argmin([qh, qe, qg]) + 1)

orden = ["N_DIAS","RET_ACUM","VAR_HIST","ES_HIST","VAR_NORMAL","ES_NORMAL","BT_INCUMPL_HIST","KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC","BETA_MERCADO","R_T","Q_DIVIDENDOS","SIGMA_HIST","BS_PUT","PUT_DELTA","COLLAR_K_CALL",
  "VALOR_BONOS","DURACION_MOD","CONVEXIDAD","CAMBIO_SHOCK_REAL","T_CLASICO","T_NW","ALFA_ANUAL","T_ALFA_NW",
  "GARCH_ALFA","GARCH_BETA","QLIKE_HIST","QLIKE_EWMA","QLIKE_GARCH","MEJOR_MODELO"]
pd.DataFrame({"metrica": orden, "valor": [out[k] for k in orden]}).to_csv(salida, index=False, float_format="%.15g")
print("listo", salida)
