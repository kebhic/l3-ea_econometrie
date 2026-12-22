/* labo.js -- les outils interactifs du site (Économétrie I, L3 EA)
   Aucune bibliothèque : du SVG et les formules du cours. */
(function () {
'use strict';
const NS = 'http://www.w3.org/2000/svg';
const f = (x, d = 2) => { const [a, b] = (Math.abs(x) < 0.5 * 10 ** -d ? 0 : x).toFixed(d).split('.'); return a.replace('-', '−').replace(/\B(?=(\d{3})+$)/g, ' ') + (b ? ',' + b : ''); };
const signe = (x, d = 2) => (x < 0 ? '− ' : '+ ') + f(Math.abs(x), d);
const S = (n, a = {}, t) => { const e = document.createElementNS(NS, n); for (const k in a) e.setAttribute(k, a[k]); if (t != null) e.textContent = t; return e; };
const H = (n, c, h) => { const e = document.createElement(n); if (c) e.className = c; if (h != null) e.innerHTML = h; return e; };
const som = a => a.reduce((s, v) => s + v, 0), moy = a => som(a) / a.length;
/* générateur à graine : les mêmes tirages pour tout le monde */
let graine = 2026;
const alea = () => { graine = (graine * 1664525 + 1013904223) >>> 0; return graine / 4294967296; };
const normale = () => Math.sqrt(-2 * Math.log(1 - alea())) * Math.cos(2 * Math.PI * alea());

function mco(x, y) {
  const mx = moy(x), my = moy(y), n = x.length;
  const Sxx = som(x.map(v => (v - mx) ** 2)), Sxy = som(x.map((v, i) => (v - mx) * (y[i] - my))), Syy = som(y.map(v => (v - my) ** 2));
  const b2 = Sxy / Sxx, b1 = my - b2 * mx, e = y.map((v, i) => v - b1 - b2 * x[i]), SCR = som(e.map(v => v * v));
  const t = b2 / Math.sqrt(SCR / (n - 2) / Sxx), DW = som(e.slice(1).map((v, i) => (v - e[i]) ** 2)) / SCR;
  return { b1, b2, e, SCR, R2: Syy ? 1 - SCR / Syy : 0, t, DW, Sxx, Sxy, my, mx };
}

/* un repère : renvoie les fonctions de passage données -> écran */
const PETIT = window.innerWidth < 760;
function repere(el, o) {
  const L = PETIT ? 480 : o.L || 720, A = PETIT ? 400 : o.A || 380, g = PETIT ? { h: 20, d: 14, b: 58, g: 58 } : { h: 16, d: 16, b: 44, g: 56 };
  const svg = S('svg', { viewBox: `0 0 ${L} ${A}`, role: 'img', 'aria-label': o.alt || 'Graphique' });
  const px = x => g.g + (x - o.x[0]) / (o.x[1] - o.x[0]) * (L - g.g - g.d), py = y => A - g.b - (y - o.y[0]) / (o.y[1] - o.y[0]) * (A - g.h - g.b);
  const ix = p => o.x[0] + (p - g.g) / (L - g.g - g.d) * (o.x[1] - o.x[0]), iy = p => o.y[0] + (A - g.b - p) / (A - g.h - g.b) * (o.y[1] - o.y[0]);
  const ax = S('g', { class: 'axes' });
  ax.append(S('path', { d: `M${g.g} ${g.h}V${A - g.b}H${L - g.d}` }));
  (o.tx || []).forEach(v => ax.append(S('text', { x: px(v), y: A - g.b + (PETIT ? 23 : 18), 'text-anchor': 'middle' }, String(v).replace('.', ','))));
  (o.ty || []).forEach(v => ax.append(S('text', { x: g.g - 9, y: py(v) + 4, 'text-anchor': 'end' }, String(v).replace('-', '−').replace('.', ','))));
  if (o.nx) ax.append(S('text', { x: L - g.d, y: A - 6, 'text-anchor': 'end', class: 'nom' }, o.nx));
  if (o.ny) ax.append(S('text', { x: g.g + 8, y: g.h + 6, class: 'nom' }, o.ny));
  const plan = S('g'); svg.append(ax, plan); el.append(svg);
  return { svg, plan, px, py, ix, iy, L, A, g };
}
const vider = n => { while (n.firstChild) n.firstChild.remove(); };
function curseur(el, nom, min, max, pas, val, faire, dec = 2) {
  const l = H('label', 'curseur'), a = H('span', 'c-nom', nom), i = H('input'), v = H('output', '', f(val, dec));
  Object.assign(i, { type: 'range', min, max, step: pas, value: val });
  i.addEventListener('input', () => { v.textContent = f(+i.value, dec); faire(+i.value); });
  l.append(a, i, v); el.append(l);
  return { set: x => { i.value = x; v.textContent = f(+i.value, dec); } };
}
function bouton(el, t, faire, c) { const b = H('button', c || '', t); b.type = 'button'; b.addEventListener('click', () => faire(b)); el.append(b); return b; }
const chiffre = (n, v, c) => `<span class="chiffre ${c || ''}"><i>${n}</i> ${v}</span>`;

/* ---------- 1. déplacer un point (accueil et chapitre 1) ---------- */
function droite(el, heros) {
  /* accueil : huit pays, données réelles (huit_pays.csv) ; ailleurs : les quatre ménages */
  const D = heros ? { x: [3.3, 4.7, 5.0, 7.9, 11.2, 11.7, 12.1, 15.3], y: [2.8, 3.6, 4.1, 5.7, 10.9, 8.5, 10.7, 8.1], n: ['Sénégal', 'Mauritanie', 'Côte d’Ivoire', 'Maroc', 'Tunisie', 'Algérie', 'Égypte', 'Gabon'], X: [2, 17], Y: [0, 14], tx: [5, 10, 15], ty: [0, 5, 10], nx: PETIT ? 'PIB par habitant (milliers $)' : 'PIB par habitant (milliers de dollars, 2019)', ny: 'consommation par habitant', d: 1, pas: 0.5 }
    : { x: [100, 200, 300, 400], y: [100, 170, 260, 330], n: ['1', '2', '3', '4'].map(v => 'ménage ' + v), X: [50, 450], Y: [0, 420], tx: [100, 200, 300, 400], ty: [0, 100, 200, 300, 400], nx: 'revenu', ny: 'consommation', d: 0, pas: 10 };
  const x = D.x, y0 = D.y, y = y0.slice();
  const lect = H('p', 'lecture'), r = repere(el, { L: heros ? 1100 : 720, A: heros ? 400 : 380, x: D.X, y: D.Y, tx: D.tx, ty: D.ty, nx: D.nx, ny: D.ny, alt: 'Une droite et ses résidus. On peut déplacer les points.' });
  const bas = H('div', 'commandes');
  const droiteL = S('line', { class: 'droite' }), res = x.map(() => S('line', { class: 'residu' })), et = x.map(() => S('text', { class: 'residu-n' }));
  const pts = x.map((_, i) => S('circle', { class: 'point prise', r: heros || PETIT ? 11 : 9, tabindex: 0, role: 'slider', 'aria-label': 'Consommation : ' + D.n[i], 'aria-valuemin': 0, 'aria-valuemax': D.Y[1] }));
  const noms = heros ? D.n.map(v => S('text', { class: 'pays' }, PETIT && D.n.indexOf(v) < 3 ? '' : v)) : [];
  r.plan.append(droiteL, ...res, ...et, ...noms, ...pts);
  const tracer = () => {
    const m = mco(x, y), h = v => m.b1 + m.b2 * v;
    droiteL.setAttribute('x1', r.px(D.X[0])); droiteL.setAttribute('x2', r.px(D.X[1])); droiteL.setAttribute('y1', r.py(h(D.X[0]))); droiteL.setAttribute('y2', r.py(h(D.X[1])));
    x.forEach((v, i) => {
      const X = r.px(v); pts[i].setAttribute('cx', X); pts[i].setAttribute('cy', r.py(y[i])); pts[i].setAttribute('aria-valuenow', f(y[i], D.d));
      for (const [k, w] of [['x1', X], ['x2', X], ['y1', r.py(y[i])], ['y2', r.py(h(v))]]) res[i].setAttribute(k, w);
      const ga = heros && PETIT && i === 4; et[i].setAttribute('text-anchor', ga ? 'end' : 'start'); et[i].setAttribute('x', X + (ga ? -10 : 16)); et[i].setAttribute('y', (r.py(y[i]) + r.py(h(v))) / 2 + 5); et[i].textContent = Math.abs(r.py(y[i]) - r.py(h(v))) < (heros ? 24 : 1) ? '' : f(m.e[i], D.d);
      if (heros) { const g = i === 4 || i === 1, haut = i === 1 || m.e[i] > 0; noms[i].setAttribute('text-anchor', g || (PETIT && i === 7) ? 'end' : 'start'); noms[i].setAttribute('x', X + (g ? (i === 1 ? 6 : -17) : PETIT && i === 7 ? 14 : 17)); noms[i].setAttribute('y', r.py(y[i]) + (i === 1 ? -26 : PETIT && i === 7 ? 34 : haut ? -8 : 20)); }
    });
    lect.innerHTML = chiffre('Ĉ', `= ${f(m.b1, heros ? 2 : 0)} ${signe(m.b2)} Y`, 'gros') + chiffre('somme des carrés des écarts', f(m.SCR, D.d), 'res') + chiffre('R²', f(m.R2));
  };
  let actif = -1;
  const pos = ev => { const b = r.svg.getBoundingClientRect(); return r.iy((ev.clientY - b.top) / b.height * r.A); };
  const borne = v => Math.max(D.Y[0], Math.min(D.Y[1], v));
  pts.forEach((p, i) => {
    p.addEventListener('pointerdown', ev => { actif = i; p.setPointerCapture(ev.pointerId); ev.preventDefault(); });
    p.addEventListener('pointermove', ev => { if (actif === i) { y[i] = borne(pos(ev)); tracer(); } });
    p.addEventListener('pointerup', () => { actif = -1; }); p.addEventListener('pointercancel', () => { actif = -1; });
    p.addEventListener('keydown', ev => { const d = { ArrowUp: D.pas, ArrowDown: -D.pas }[ev.key]; if (d) { y[i] = borne(y[i] + d); tracer(); ev.preventDefault(); } });
  });
  bas.append(lect); bouton(bas, 'Revenir aux données', () => { y0.forEach((v, i) => { y[i] = v; }); tracer(); }); el.append(bas); tracer();
}

/* ---------- 2. chercher la droite des moindres carrés ---------- */
function carres(el) {
  const x = [100, 200, 300, 400], y = [100, 170, 260, 330], m = mco(x, y); let b1 = 80, b2 = 0.4;
  const r = repere(el, { x: [50, 450], y: [0, 420], tx: x, ty: [0, 100, 200, 300, 400], nx: 'revenu', ny: 'consommation' }), c = H('div', 'commandes'), l = H('p', 'lecture');
  const t = () => {
    vider(r.plan); const h = v => b1 + b2 * v; let s = 0;
    x.forEach((v, i) => { const e = y[i] - h(v); s += e * e; const k = Math.abs(r.py(y[i]) - r.py(h(v))); r.plan.append(S('rect', { class: 'carre', x: r.px(v), y: Math.min(r.py(y[i]), r.py(h(v))), width: k, height: k })); });
    r.plan.append(S('line', { class: 'droite', x1: r.px(50), x2: r.px(450), y1: r.py(h(50)), y2: r.py(h(450)) }));
    x.forEach((v, i) => r.plan.append(S('circle', { class: 'point', r: 8, cx: r.px(v), cy: r.py(y[i]) })));
    l.innerHTML = chiffre('somme des carrés', f(s, 0), 'res gros') + chiffre('le minimum', f(m.SCR, 0)) + (s < m.SCR * 1.15 ? '<strong class="gagne">Vous y êtes : c’est la droite des moindres carrés.</strong>' : '');
  };
  const c1 = curseur(c, 'constante b₁', -50, 150, 1, b1, v => { b1 = v; t(); }, 0), c2 = curseur(c, 'pente b₂', 0, 1.2, 0.01, b2, v => { b2 = v; t(); });
  c.append(l); bouton(c, 'Montrer la solution', () => { b1 = m.b1; b2 = m.b2; c1.set(b1); c2.set(b2); t(); }); el.append(c); t();
}

/* ---------- 3. la variable absente ---------- */
function omise(el) {
  const n = 120, a = [], u = [], w = []; graine = 7; for (let i = 0; i < n; i++) { a.push(normale()); u.push(normale()); w.push(normale()); }
  let g = 1, c = 0.6; const vrai = 0.5;
  const r = repere(el, { x: [-3.5, 3.5], y: [-5, 5], tx: [-3, -2, -1, 0, 1, 2, 3], ty: [-4, -2, 0, 2, 4], nx: 'x (école)', ny: 'y (salaire)' }), k = H('div', 'commandes'), l = H('p', 'lecture');
  const t = () => {
    vider(r.plan); const x = a.map((v, i) => c * v + Math.sqrt(1 - c * c) * u[i]), y = x.map((v, i) => vrai * v + g * a[i] + 0.6 * w[i]), m = mco(x, y);
    x.forEach((v, i) => r.plan.append(S('circle', { class: a[i] > 0 ? 'point haut' : 'point bas', r: 4.5, cx: r.px(v), cy: r.py(y[i]) })));
    const d = (b1, b2, cl) => r.plan.append(S('line', { class: cl, x1: r.px(-3.3), x2: r.px(3.3), y1: r.py(b1 - 3.3 * b2), y2: r.py(b1 + 3.3 * b2) }));
    d(0, vrai, 'droite vraie'); d(m.b1, m.b2, 'droite');
    l.innerHTML = chiffre('vraie pente', f(vrai)) + chiffre('pente estimée', f(m.b2), 'gros') + chiffre('biais prévu', `${f(g)} × ${f(c)} = ${f(g * c)}`, 'res');
  };
  curseur(k, 'effet de la capacité sur y', -1.5, 1.5, 0.1, g, v => { g = v; t(); }, 1); curseur(k, 'lien entre capacité et x', -0.9, 0.9, 0.1, c, v => { c = v; t(); }, 1);
  k.append(l); el.append(k); t();
}

/* ---------- 4. lire un graphique de résidus ---------- */
function residus(el) {
  const cas = { ok: ['Rien à signaler', 'Les points sont répartis au hasard autour de zéro : c’est ce que l’on veut.'], courbe: ['Une courbe', 'La relation n’est pas une droite : test RESET, logarithme ou carré.'], entonnoir: ['Un entonnoir', 'La variance grandit avec x : test de Breusch–Pagan, erreurs-types robustes.'], lie: ['Des erreurs liées', 'Un résidu ressemble au précédent : Durbin–Watson, Breusch–Godfrey (chapitre 9).'], loin: ['Un point isolé', 'Une observation loin des autres : levier et distance de Cook.'] };
  let vrai, bons = 0, total = 0, dernier = '';
  const r = repere(el, { x: [0, 10], y: [-4, 4], ty: [-3, 0, 3], nx: 'valeur calculée ŷ', ny: 'résidu e', A: 320 }), k = H('div', 'commandes'), l = H('p', 'lecture'), b = {}; graine = Date.now() >>> 0;
  const neuf = () => {
    const cles = Object.keys(cas).filter(c => c !== dernier); vrai = cles[Math.floor(alea() * cles.length)]; dernier = vrai; vider(r.plan); let av = 0;
    r.plan.append(S('line', { class: 'zero', x1: r.px(0), x2: r.px(10), y1: r.py(0), y2: r.py(0) }));
    for (let i = 0; i < 60; i++) {
      const x = 0.2 + i * 0.16, z = normale(); let e = z * 0.85;
      if (vrai === 'courbe') e = 0.13 * (x - 5) ** 2 - 1.2 + z * 0.5; if (vrai === 'entonnoir') e = z * (0.12 + 0.155 * x); if (vrai === 'lie') { av = 0.93 * av + z * 0.42; e = av; }
      if (vrai === 'loin') e = i === 47 ? 3.6 : z * 0.55;
      e = Math.max(-3.8, Math.min(3.8, e)); r.plan.append(S('line', { class: 'residu fin', x1: r.px(x), x2: r.px(x), y1: r.py(0), y2: r.py(e) }), S('circle', { class: 'point', r: 4.5, cx: r.px(x), cy: r.py(e) }));
    }
    for (const c in b) { b[c].disabled = false; b[c].className = 'choix'; } l.innerHTML = 'Que voyez-vous dans ces résidus ?' + (total ? ` <span class="score">${bons} sur ${total}</span>` : '');
  };
  const g = H('div', 'rangee'); for (const c in cas) b[c] = bouton(g, cas[c][0], () => {
    total++; const juste = c === vrai; if (juste) bons++; for (const d in b) b[d].disabled = true; b[vrai].classList.add('juste'); if (!juste) b[c].classList.add('rate');
    l.innerHTML = `<strong>${juste ? 'Oui.' : 'Non, c’était : ' + cas[vrai][0].toLowerCase() + '.'}</strong> ${cas[vrai][1]} <span class="score">${bons} sur ${total}</span>`; }, 'choix');
  k.append(l, g); bouton(k, 'Un autre graphique', neuf); el.append(k); neuf();
}

/* ---------- 5. trop simple, trop compliqué (choisir un modèle) ---------- */
function resoudre(A, b) { const n = b.length, M = A.map((r, i) => [...r, b[i]]); for (let i = 0; i < n; i++) { let p = i; for (let j = i + 1; j < n; j++) if (Math.abs(M[j][i]) > Math.abs(M[p][i])) p = j; [M[i], M[p]] = [M[p], M[i]]; for (let j = 0; j < n; j++) if (j !== i) { const q = M[j][i] / M[i][i]; for (let c = i; c <= n; c++) M[j][c] -= q * M[i][c]; } } return M.map((r, i) => r[n] / r[i]); }
function degre(el) {
  graine = 41; const vraie = x => 2 + 2.2 * x - 1.1 * x * x, base = Array.from({ length: 12 }, (_, i) => -1 + 2 * i / 11), y = base.map(v => vraie(v) + 0.75 * normale()), xt = Array.from({ length: 12 }, (_, i) => -0.95 + 1.9 * i / 11), yt = xt.map(v => vraie(v) + 0.75 * normale()); let d = 1;
  const r = repere(el, { x: [-1.1, 1.1], y: [-4, 6], ty: [-4, -2, 0, 2, 4, 6], nx: 'x', ny: 'y' }), k = H('div', 'commandes'), l = H('p', 'lecture');
  /* base de Tchebychev : calcul stable même au degré 9 */
  const B = (x, d) => { const p = [1, x]; for (let i = 2; i <= d; i++) p.push(2 * x * p[i - 1] - p[i - 2]); return p.slice(0, d + 1); };
  const ajuster = d => { const X = base.map(v => B(v, d)), A = X[0].map((_, i) => X[0].map((_, j) => som(X.map(q => q[i] * q[j])))), b = X[0].map((_, i) => som(X.map((q, h) => q[i] * y[h]))); const c = resoudre(A, b); return x => som(B(x, d).map((v, i) => v * c[i])); };
  const t = () => {
    vider(r.plan); const h = ajuster(d); let p = ''; for (let i = 0; i <= 160; i++) { const x = -1 + i / 80; p += (i ? 'L' : 'M') + r.px(x).toFixed(1) + ' ' + r.py(Math.max(-4, Math.min(6, h(x)))).toFixed(1); }
    r.plan.append(S('path', { class: 'droite courbe', d: p })); base.forEach((v, i) => r.plan.append(S('circle', { class: 'point', r: 6, cx: r.px(v), cy: r.py(y[i]) }))); xt.forEach((v, i) => r.plan.append(S('circle', { class: 'point neuf', r: 5.5, cx: r.px(v), cy: r.py(yt[i]) })));
    const e1 = Math.sqrt(moy(base.map((v, i) => (y[i] - h(v)) ** 2))), e2 = Math.sqrt(moy(xt.map((v, i) => (yt[i] - h(v)) ** 2)));
    l.innerHTML = chiffre('erreur sur les données connues', f(e1)) + chiffre('erreur sur les données nouvelles', f(e2), 'res gros') + (d === 1 ? 'Trop simple.' : d >= 6 ? 'Trop compliqué : la courbe suit le bruit.' : '');
  };
  curseur(k, 'degré du polynôme', 1, 9, 1, d, v => { d = v; t(); }, 0); k.append(l, H('p', 'legende', '<i class="p1"></i> données connues <i class="p2"></i> données nouvelles')); el.append(k); t();
}

/* ---------- 6. offre et demande ---------- */
function marche(el) {
  let o = 0, d = 0; const r = repere(el, { x: [0, 12], y: [-2, 14], tx: [0, 4, 8, 12], ty: [0, 4, 8, 12], nx: 'quantité', ny: 'prix' }), k = H('div', 'commandes'), l = H('p', 'lecture'), traces = [];
  const t = garder => {
    vider(r.plan); const q = (10 + d + o - 2) / 2, p = 2 - o + q; if (garder) { traces.push([q, p]); if (traces.length > 40) traces.shift(); }
    const L = (y1, y2, c, n, yn) => { r.plan.append(S('line', { class: c, x1: r.px(0.3), x2: r.px(9), y1: r.py(y1), y2: r.py(y2) }), S('text', { class: 'nom-l ' + c, x: r.px(9) + 8, y: r.py(y2) + 5 }, n)); };
    L(10 + d - 0.3, 10 + d - 9, 'droite', 'demande'); L(2 - o + 0.3, 2 - o + 9, 'droite alt', 'offre');
    traces.forEach(a => r.plan.append(S('circle', { class: 'point trace', r: 4, cx: r.px(a[0]), cy: r.py(a[1]) }))); r.plan.append(S('circle', { class: 'point', r: 8, cx: r.px(q), cy: r.py(p) }));
    l.innerHTML = chiffre('prix observé', f(p, 1), 'gros') + chiffre('quantité observée', f(q, 1), 'gros') + (traces.length > 3 ? 'Regardez les points : quelle courbe dessinent-ils ?' : 'Bougez <strong>seulement</strong> l’offre, puis seulement la demande.');
  };
  curseur(k, 'l’offre se déplace (météo)', -3, 3, 0.5, 0, v => { o = v; t(true); }, 1); curseur(k, 'la demande se déplace (revenu)', -3, 3, 0.5, 0, v => { d = v; t(true); }, 1); k.append(l);
  bouton(k, 'Effacer les points', () => { traces.length = 0; t(true); }); el.append(k); t(true);
}

/* ---------- 7. deux marches aléatoires sans lien ---------- */
function marches(el) {
  graine = 17; let x, y, faux = 0, n = 0, diff = false; const T = 100, r = repere(el, { x: [0, T], y: [-20, 20], tx: [0, 25, 50, 75, 100], ty: [-20, -10, 0, 10, 20], nx: 'temps', ny: 'deux séries sans aucun lien', A: 340 }), k = H('div', 'commandes'), l = H('p', 'lecture');
  const t = compter => {
    vider(r.plan); const c = (s, cl) => { let p = ''; s.forEach((v, i) => { p += (i ? 'L' : 'M') + r.px(i).toFixed(1) + ' ' + r.py(Math.max(-20, Math.min(20, v))).toFixed(1); }); r.plan.append(S('path', { class: cl, d: p })); };
    const dx = x.slice(1).map((v, i) => v - x[i]), dy = y.slice(1).map((v, i) => v - y[i]); c(diff ? dx : x, 'droite courbe'); c(diff ? dy : y, 'droite alt courbe');
    const a = mco(x, y), b = mco(dx, dy), m = diff ? b : a; if (compter) { n++; if (Math.abs(a.t) > 1.98) faux++; }
    l.innerHTML = chiffre('R²', f(m.R2), 'gros') + chiffre('t de la pente', f(m.t, 1), Math.abs(m.t) > 1.98 ? 'res gros' : 'gros') + chiffre('DW', f(m.DW)) + `<span class="phrase">${Math.abs(m.t) > 1.98 ? 'La relation paraît « significative ». Pourtant, il n’y en a aucune.' : 'On ne trouve pas de relation : c’est la bonne réponse.'} En niveau : ${faux} fausse${faux > 1 ? 's' : ''} relation${faux > 1 ? 's' : ''} sur ${n} tirage${n > 1 ? 's' : ''}.</span>`;
  };
  const tirer = () => { const g = () => { let s = 0; return Array.from({ length: T }, () => (s += normale())); }; x = g(); y = g(); t(true); };
  k.append(l); bouton(k, 'Tirer deux nouvelles séries', tirer); bouton(k, 'Passer en différence', b => { diff = !diff; b.textContent = diff ? 'Revenir au niveau' : 'Passer en différence'; t(false); }); el.append(k); tirer();
}

/* ---------- 8. la mémoire d'un choc ---------- */
function choc(el) {
  let p = 0.5; const r = repere(el, { x: [0, 12], y: [0, 4.4], tx: [0, 2, 4, 6, 8, 10, 12], ty: [0, 1, 2, 3, 4], nx: 'dates après le choc', ny: 'effet restant', A: 300 }), k = H('div', 'commandes'), l = H('p', 'lecture');
  const t = () => { vider(r.plan); for (let h = 0; h <= 12; h++) { const v = 4 * p ** h; r.plan.append(S('line', { class: 'residu', x1: r.px(h), x2: r.px(h), y1: r.py(0), y2: r.py(v) }), S('circle', { class: 'point', r: 6, cx: r.px(h), cy: r.py(v) })); }
    l.innerHTML = chiffre('effet après 1 date', f(4 * p), 'gros') + chiffre('après 5 dates', f(4 * p ** 5), 'gros') + (p >= 1 ? '<strong>Racine unitaire : la série n’oublie jamais.</strong>' : p > 0.9 ? 'La série oublie très lentement.' : 'La série oublie : elle est stationnaire.'); };
  curseur(k, 'mémoire φ', 0, 1, 0.05, p, v => { p = v; t(); }); k.append(l); el.append(k); t();
}

/* ---------- 9. trois boutiques : les effets fixes ---------- */
function panel(el) {
  const x = [2, 3, 4, 5, 6, 7, 8, 9, 10], y = [12, 10, 8, 18, 14, 13, 21, 21, 18], id = [0, 0, 0, 1, 1, 1, 2, 2, 2]; let a = 0, vise = 0, anim = 0;
  const m = v => [0, 1, 2].map(i => moy(v.filter((_, j) => id[j] === i))), mx = m(x), my = m(y), r = repere(el, { x: [0, 12], y: [4, 26], tx: [0, 2, 4, 6, 8, 10, 12], ty: [5, 10, 15, 20, 25], nx: 'prix', ny: 'ventes de trois boutiques' }), k = H('div', 'commandes'), l = H('p', 'lecture');
  const t = () => { vider(r.plan); const X = x.map((v, i) => v - a * (mx[id[i]] - 6)), Y = y.map((v, i) => v - a * (my[id[i]] - 15)), d = mco(X, Y);
    r.plan.append(S('line', { class: 'droite', x1: r.px(0.5), x2: r.px(11.5), y1: r.py(d.b1 + 0.5 * d.b2), y2: r.py(d.b1 + 11.5 * d.b2) })); X.forEach((v, i) => r.plan.append(S('circle', { class: 'point g' + id[i], r: 8, cx: r.px(v), cy: r.py(Y[i]) })));
    l.innerHTML = chiffre('pente', f(d.b2, 1), 'gros') + (a > 0.99 ? 'Dans chaque boutique, un prix plus haut <strong>baisse</strong> les ventes.' : a < 0.01 ? 'Toutes les données ensemble : un prix plus haut semble <strong>augmenter</strong> les ventes !' : ''); };
  const pas = () => { a += (vise - a) * 0.14; if (Math.abs(vise - a) < 0.01) { a = vise; t(); return; } t(); anim = requestAnimationFrame(pas); };
  k.append(l); bouton(k, 'Retirer la moyenne de chaque boutique', b => { vise = 1 - vise; b.textContent = vise ? 'Remettre les moyennes' : 'Retirer la moyenne de chaque boutique'; cancelAnimationFrame(anim); if (matchMedia('(prefers-reduced-motion: reduce)').matches) { a = vise; t(); } else pas(); }); el.append(k); t();
}

const outils = {
  heros: ['', el => droite(el, true)],
  droite: ['Déplacez un ménage : la droite le suit', droite, 'Montez ou descendez un point avec la souris, le doigt ou les flèches du clavier.'],
  carres: ['Trouvez vous-même la meilleure droite', carres, 'Chaque carré est le carré d’un résidu. Rendez leur somme la plus petite possible.'],
  omise: ['Une variable absente fausse la pente', omise, 'La capacité n’est pas dans le modèle. Les points roses ont une grande capacité, les bleus une petite. Ligne coupée : la vérité.'],
  residus: ['Lisez les résidus', residus, 'Un bon modèle laisse des résidus sans forme. Trouvez le défaut.'],
  degre: ['Trop simple, trop compliqué', degre, 'Augmentez le degré : l’erreur sur les données connues baisse toujours. Et sur les données nouvelles ?'],
  marche: ['Qui dessine la courbe ?', marche, 'On ne voit que le point d’équilibre. Pour voir la demande, c’est l’offre qui doit bouger.'],
  marches: ['Une fausse relation, en un clic', marches, 'Les deux séries sont tirées au hasard, séparément.'],
  choc: ['Combien de temps dure un choc ?', choc, 'Un choc de 4 arrive à la date 0. On regarde ce qui reste.'],
  panel: ['La pente change de signe', panel, 'Trois boutiques, trois années (série n°09, exercice 1).']
};
document.querySelectorAll('.labo[data-outil]').forEach(el => {
  const o = outils[el.dataset.outil]; if (!o) return;
  if (o[0]) el.append(H('p', 'labo-titre', o[0]), H('p', 'labo-aide', o[2] || '')); o[1](el);
});

/* ---------- vrai ou faux ---------- */
document.querySelectorAll('.vf').forEach(q => {
  const b = H('div', 'vf-b'), x = q.querySelector('.vf-exp'), rep = q.dataset.rep;
  ['vrai', 'faux'].forEach(r => bouton(b, r === 'vrai' ? 'Vrai' : 'Faux', bt => {
    b.querySelectorAll('button').forEach(z => { z.disabled = true; if (z.textContent.toLowerCase() === rep) z.classList.add('juste'); }); const ok = r === rep; if (!ok) bt.classList.add('rate');
    x.classList.add('vu'); x.insertAdjacentHTML('afterbegin', `<strong>${ok ? 'Bonne réponse.' : 'Non : c’est ' + rep + '.'}</strong> `); x.setAttribute('role', 'status'); }, 'choix'));
  q.insertBefore(b, x);
});
})();
/* une formule du texte plus large que le téléphone passe seule sur sa ligne et défile */
window.addEventListener('load', () => { const v = () => document.querySelectorAll('.math.inline mjx-container').forEach(m => { const l = m.closest('p, li, td, div'); if (!l || m.closest('td')) return; const c = l.getBoundingClientRect(); if (c.width && m.getBoundingClientRect().right > c.right + 2) { m.classList.add('trop-large'); const k = m.closest('.coller'); if (k) k.style.whiteSpace = 'normal'; } });
  [600, 1500, 4000].forEach(t => setTimeout(v, t)); document.querySelectorAll('details').forEach(d => d.addEventListener('toggle', () => setTimeout(v, 50))); });
