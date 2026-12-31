"""
captures.py — parcourt l'application RegPoly avec Playwright, vérifie
qu'aucune erreur n'apparaît et produit les captures d'écran du manuel.

Usage : python3 captures.py URL DOSSIER_IMAGES
MathJax est servi depuis une copie locale (MATHJAX_DIR) si le CDN est
inaccessible ; les polices distantes sont bloquées.
"""
import os, re, sys
from playwright.sync_api import sync_playwright

URL = sys.argv[1] if len(sys.argv) > 1 else "http://127.0.0.1:7783"
OUT = sys.argv[2] if len(sys.argv) > 2 else "images"
MATHJAX_DIR = os.environ.get("MATHJAX_DIR", "/tmp/claude-0/src/mj/package")
os.makedirs(OUT, exist_ok=True)
erreurs = []


def attendre(page, extra=0.8):
    page.wait_for_timeout(300)
    page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=60000)
    page.wait_for_timeout(int(extra * 1000))


def onglet(page, nom):
    page.locator("#main_tab a", has_text=nom).first.click()
    attendre(page, 2)


def choisir(page, ident, valeur):
    page.evaluate(f"$('#{ident}')[0].selectize.setValue('{valeur}')")
    attendre(page, 1.5)


def cocher(page, ident, etat=True):
    page.evaluate(f"$('#{ident}').prop('checked', {str(etat).lower()}).trigger('change')")
    attendre(page, 1.5)


def nombre(page, ident, valeur):
    page.evaluate(f"$('#{ident}').val({valeur}).trigger('change')")
    attendre(page, 1.5)


def labo(page, k):
    noms = page.evaluate("Object.values($('#labo')[0].selectize.options).map(o => o.value)")
    nom = [n for n in noms if n.startswith(f"Laboratoire {k} ")][0]
    choisir(page, "labo", nom)
    attendre(page, 2.5)


def verifier(page, contexte):
    errs = [e for e in page.locator(".shiny-output-error:visible").all_inner_texts() if e.strip()]
    if errs:
        erreurs.append(f"{contexte} : {errs}")


def capture_zone(page, nom, selecteurs, marge=4):
    js = """(sels) => {
        const boites = [];
        const ajouter = (e) => {
          const b = e.getBoundingClientRect();
          if (getComputedStyle(e).display === 'contents' || b.width === 0 || b.height === 0) {
            for (const c of e.children) ajouter(c); return; }
          boites.push(b); };
        for (const s of sels) for (const e of document.querySelectorAll(s)) ajouter(e);
        return boites.map(b => ({x: b.left + window.scrollX, y: b.top + window.scrollY, r: b.right + window.scrollX, b: b.bottom + window.scrollY})); }"""
    boites = page.evaluate(js, selecteurs)
    if not boites:
        erreurs.append(f"capture {nom} : aucun élément visible"); return
    x1 = min(b["x"] for b in boites); y1 = min(b["y"] for b in boites)
    x2 = max(b["r"] for b in boites); y2 = max(b["b"] for b in boites)
    chemin = os.path.join(OUT, nom + ".png")
    page.screenshot(path=chemin, full_page=True,
                    clip={"x": max(0, x1 - marge), "y": max(0, y1 - marge),
                          "width": x2 - x1 + 2 * marge, "height": y2 - y1 + 2 * marge})
    print("capture", chemin)


with sync_playwright() as p:
    nav = p.chromium.launch()
    page = nav.new_page(viewport={"width": 1400, "height": 1000}, device_scale_factor=1.5)
    page.on("pageerror", lambda e: erreurs.append("pageerror : " + str(e)))
    page.route(re.compile(r"https://fonts\.(googleapis|gstatic)\.com/.*"), lambda r: r.abort())

    def servir_mathjax(route):
        rel = re.sub(r"^https://[^/]+/(mathjax/|ajax/libs/mathjax/)?(latest|[0-9.]+)/", "", route.request.url).split("?")[0]
        chemin = os.path.join(MATHJAX_DIR, rel)
        route.fulfill(path=chemin) if os.path.exists(chemin) else route.abort()
    page.route(re.compile(r"https://(mathjax\.rstudio\.com|cdn\.jsdelivr\.net/npm/mathjax@[^/]+|cdnjs\.cloudflare\.com/ajax/libs/mathjax/[^/]+)/.*"), servir_mathjax)

    page.goto(URL); attendre(page, 3)
    verifier(page, "Introduction")
    page.screenshot(path=os.path.join(OUT, "app-introduction.png")); print("capture app-introduction")
    page.set_viewport_size({"width": 1400, "height": 2600})

    # ── Fil rouge : laboratoire 2, modèle linéaire ─────────────────────
    onglet(page, "Application")
    labo(page, 2); verifier(page, "Labo 2")
    capture_zone(page, "app-barre", [".regpoly-sidebar"])
    capture_zone(page, "app-population", ["#info_population", "#info_erreur"])
    capture_zone(page, "app-lineaire", ["#kpi_row", "#poly_plot", "#lecture_ajustement"])
    cocher(page, "show_residuals", True)
    capture_zone(page, "app-residus-lineaire", ["#resid_plot"])
    choisir(page, "fit_degree", "2"); verifier(page, "Labo 2 degré 2")
    capture_zone(page, "app-quadratique", ["#kpi_row", "#poly_plot", "#lecture_ajustement"])
    capture_zone(page, "app-residus-quadratique", ["#resid_plot"])
    choisir(page, "fit_degree", "3")
    capture_zone(page, "app-tableaux", ["#polynomial_equation", "#regression_results", "#hierarch"])
    cocher(page, "show_residuals", False)

    # ── Laboratoire 5 : validation et choix du degré ───────────────────
    labo(page, 5); cocher(page, "show_validation", True)
    choisir(page, "fit_degree", "5"); verifier(page, "Labo 5 validation")
    capture_zone(page, "app-validation", ["#kpi_row", "#validation_diag", "#poly_plot"])
    onglet(page, "Choix du degré"); verifier(page, "Choix du degré")
    capture_zone(page, "app-choix-degre", ["#degres_plot", "#degres_lecture", "#degres_table"])
    cocher(page, "show_validation", False)

    # ── Laboratoire 6 : prédiction ─────────────────────────────────────
    labo(page, 6)
    onglet(page, "Prédiction")
    nombre(page, "x_pred", 0); verifier(page, "Prédiction x = 0")
    capture_zone(page, "app-prediction-centre", ["#pred_result", "#pred_plot"])
    nombre(page, "x_pred", 5); verifier(page, "Prédiction x = 5")
    if "extrapolation" not in page.locator("#pred_result").inner_text():
        erreurs.append("Prédiction : avertissement d'extrapolation absent")
    capture_zone(page, "app-prediction-extrapolation", ["#pred_result", "#pred_plot"])
    capture_zone(page, "app-prediction-degres", ["#pred_degres"])

    # ── Reproductibilité : graine 0 et bascule de la validation ────────
    onglet(page, "Application")
    nombre(page, "seed_val", 0)
    k1 = page.locator("#kpi_row").inner_text()
    cocher(page, "show_validation", True); cocher(page, "show_validation", False)
    if page.locator("#kpi_row").inner_text() != k1:
        erreurs.append("Graine 0 : la bascule de la validation a changé les données")

    nav.close()

print("=== Aucune erreur ===" if not erreurs else "ERREURS :\n" + "\n".join(erreurs))
