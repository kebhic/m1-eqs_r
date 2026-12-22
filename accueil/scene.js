/* Accueil : la console tape le code, R répond, puis le tracé se construit.
   Les données viennent de scenes.js, produit par R (outils/construire_accueil.R). */
(function () {
  var S = window.SCENES, racine = document.getElementById('studio');
  if (!S || !racine) return;
  var $ = function (c) { return racine.querySelector(c); };
  var ecran = $('.st-ecran'), toile = $('canvas'), choix = $('.st-choix'), pause = $('.st-pause'), titre = $('.st-titre');
  var g = toile.getContext('2d');
  var calme = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var BLEU = '#7DB2F7', OR = '#F2B134', VERT = '#5FD3A0', CLAIR = '#DCE7F5', GRIS = '#8FA6C4', TRAIT = 'rgba(160,185,220,.18)';
  var W = 0, H = 0, i = 0, tour = 0, arret = calme, visible = true, avance = 0, dernier = 0, duree = 1, anim = 0;

  /* ---------- couleurs du code */
  function ech(s) { return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;'); }
  var RE = /(#.*)|("[^"]*"?)|(\b(?:function|for|in|if|TRUE|FALSE)\b)|([A-Za-z_.][\w.]*(?=\())|(\b\d+\.?\d*\b)|(<-|%\*%|~)|([\s\S])/g;
  function colore(s) {
    return s.replace(RE, function (m, com, ch, cle, fn, nb, op) {
      var c = com ? 'com' : ch ? 'ch' : cle ? 'cle' : fn ? 'fn' : nb ? 'nb' : op ? 'op' : '';
      return c ? '<i class="' + c + '">' + ech(m) + '</i>' : ech(m);
    });
  }
  function entree(s) { return s.split('\n').map(function (l, k) { return '<b>' + (k ? '+ ' : '&gt; ') + '</b>' + colore(l); }).join('\n') + '\n'; }

  /* ---------- le programme d'une scène : une suite de frappes, de réponses et d'attentes, en millisecondes */
  function plan(s) {
    var t = 250, p = [], total = 0;
    s.etapes.forEach(function (e) { total += e.c.length; });
    var v = Math.min(26, 5200 / total);
    s.etapes.forEach(function (e) {
      p.push({ a: t, b: t + e.c.length * v, e: e }); t += e.c.length * v + 130;
      if (e.s) t += 420;
    });
    return { p: p, fin: t };
  }
  var plans = S.map(plan), TRACE = 3600, POSE = 3200;

  function texte(k, t) {
    var h = '', P = plans[k].p, encours = false;
    for (var n = 0; n < P.length; n++) {
      var x = P[n];
      if (t < x.a) break;
      if (t < x.b) { h += entree(x.e.c.slice(0, Math.ceil((t - x.a) / (x.b - x.a) * x.e.c.length))).replace(/\n$/, '') + '<u></u>'; encours = true; break; }
      h += entree(x.e.c);
      if (x.e.s && t > x.b + 160) h += '<s>' + ech(x.e.s) + '</s>\n';
    }
    if (!encours) h += '<b>&gt; </b><u></u>';
    if (h !== texte.h) { ecran.innerHTML = texte.h = h; ecran.scrollTop = ecran.scrollHeight; }
  }

  /* ---------- outils de dessin */
  function borne(x) { return x < 0 ? 0 : x > 1 ? 1 : x; }
  function doux(x) { x = borne(x); return x * x * (3 - 2 * x); }
  function phase(t, a, b) { return doux((t - a) / (b - a)); }
  function mel(a, b, u) { return a + (b - a) * u; }
  function ligne(P, c, l, tirets) { g.beginPath(); P.forEach(function (p, k) { k ? g.lineTo(p[0], p[1]) : g.moveTo(p[0], p[1]); }); g.strokeStyle = c; g.lineWidth = l || 2; g.setLineDash(tirets || []); g.stroke(); g.setLineDash([]); }
  function point(x, y, r, c) { g.beginPath(); g.arc(x, y, r, 0, 7); g.fillStyle = c; g.fill(); }
  function mot(s, x, y, c, al, gras) { g.font = (gras ? '600 ' : '') + '13px "Fira Sans", system-ui, sans-serif'; g.fillStyle = c || GRIS; g.textAlign = al || 'left'; g.fillText(s, x, y); }
  function fr(x, d) { return x.toFixed(d).replace('.', ','); }
  function repere(x0, x1, y0, y1, gx, gy, nx, ny) {
    var G = 40, D = W - 16, Ht = 34, B = H - 42;
    var X = function (x) { return G + (x - x0) / (x1 - x0) * (D - G); }, Y = function (y) { return B - (y - y0) / (y1 - y0) * (B - Ht); };
    gy.forEach(function (v) { ligne([[G, Y(v)], [D, Y(v)]], TRAIT, 1); mot(String(v).replace('.', ','), G - 7, Y(v) + 4, GRIS, 'right'); });
    gx.forEach(function (v) { var a = v.length ? v : [v, String(v).replace('.', ',')]; mot(a[1], X(a[0]), B + 17, GRIS, 'center'); });
    ligne([[G, B], [D, B]], GRIS, 1);
    if (nx) mot(nx, (G + D) / 2, H - 7, CLAIR, 'center');
    if (ny) mot(ny, 10, 18, CLAIR);
    return { X: X, Y: Y, B: B, D: D, G: G, T: Ht };
  }
  function partiel(P, u) { /* une courbe parcourue à la fraction u */
    var m = u * (P.length - 1), k = Math.floor(m), Q = P.slice(0, k + 1);
    if (k < P.length - 1) Q.push([mel(P[k][0], P[k + 1][0], m - k), mel(P[k][1], P[k + 1][1], m - k)]);
    return Q;
  }

  /* ---------- les tracés ; u va de 0 à 1 */
  var T = {
    barres: function (d, u) {
      var r = repere(0, 5, 0, 16, [[.5, 'ét. 1'], [1.5, '2'], [2.5, '3'], [3.5, '4'], [4.5, '5']], [0, 5, 10, 15], '', 'note'), l = (r.D - r.G) / 5;
      d.y.forEach(function (y, k) {
        var a = phase(u, k * .1, k * .1 + .3), b = r.Y(y * a);
        g.fillStyle = y >= 10 && u > .75 ? BLEU : '#3D6FAE'; g.fillRect(r.X(k) + l * .15, b, l * .7, r.B - b);
        if (a > .9) mot(String(y), r.X(k + .5), b - 6, CLAIR, 'center', true);
      });
      var m = phase(u, .72, .95); if (m) { ligne([[r.G, r.Y(d.m)], [mel(r.G, r.D, m), r.Y(d.m)]], OR, 2.5); if (m > .95) mot('moyenne ' + fr(d.m, 1), r.G + 6, r.Y(d.m) - 6, OR, 'left', true); }
    },
    marche: function (d, u) {
      var L = Math.log10, r = repere(0, 3, 1, 6, [[0, '1'], [1, '10'], [2, '100'], [3, '1000']], [1, 2, 3, 4, 5, 6], 'nombre de lancers', 'moyenne');
      ligne([[r.G, r.Y(d.cible)], [r.D, r.Y(d.cible)]], OR, 1.5, [6, 5]); mot('espérance 3,5', r.D, r.Y(d.cible) + 18, OR, 'right', true);
      var P = partiel(d.x.map(function (x, k) { return [r.X(L(x)), r.Y(d.y[k])]; }), phase(u, 0, .95)), z = P[P.length - 1];
      ligne(P, BLEU, 2.2); point(z[0], z[1], 5, CLAIR);
    },
    histo: function (d, u) {
      var r = repere(.28, .72, 0, 8.5, [.3, .4, .5, .6, .7], [0, 4, 8], 'moyenne de 30 tirages', 'densité'), m = phase(u, 0, .7) * (d.n.length - 1) + .999 * phase(u, 0, .08), k = Math.min(Math.floor(m), d.n.length - 1), v = m - k;
      var bas = k ? d.H[k - 1] : d.H[0].map(function () { return 0; });
      d.H[k].forEach(function (y, j) { var h = r.Y(mel(bas[j], y, doux(v))), a = r.X(d.b[j]), b = r.X(d.b[j + 1]); g.fillStyle = '#3D6FAE'; g.fillRect(a + 1, h, b - a - 2, r.B - h); });
      mot('n = ' + (d.n[k]).toLocaleString('fr-FR'), r.D, r.T - 14, CLAIR, 'right', true);
      var c = phase(u, .7, .97), P = []; for (var x = .28; x <= .7201; x += .005) P.push([r.X(x), r.Y(Math.exp(-Math.pow((x - d.mu) / d.s, 2) / 2) / d.s / 2.5066)]);
      if (c) ligne(partiel(P, c), OR, 3);
    },
    mco: function (d, u) {
      var r = repere(15, 100, 8, 48, [20, 40, 60, 80, 100], [10, 20, 30, 40], 'population urbaine (%)', 'analphabétisme (%)'), n = d.x.length, my = d.y.reduce(function (a, b) { return a + b; }) / n, mx = d.x.reduce(function (a, b) { return a + b; }) / n;
      var e = phase(u, .5, .85), pe = d.b[1] * e, f = function (x) { return my + pe * (x - mx); }, v = phase(u, .38, .48);
      if (v) d.x.forEach(function (x, k) { ligne([[r.X(x), r.Y(d.y[k])], [r.X(x), r.Y(mel(d.y[k], f(x), v))]], 'rgba(242,177,52,.38)', 1); });
      d.x.forEach(function (x, k) { var a = phase(u, k / n * .3, k / n * .3 + .06); if (a) point(r.X(x), r.Y(d.y[k]), 4.2 * a, BLEU); });
      if (v) ligne([[r.X(17), r.Y(f(17))], [r.X(mel(17, 99, v)), r.Y(f(mel(17, 99, v)))]], OR, 3);
      if (e > .98) mot('y = ' + fr(d.b[0], 1) + ' − ' + fr(-d.b[1], 2) + ' x', r.D, r.T - 14, OR, 'right', true);
    },
    contour: function (d, u) {
      var r = repere(0, 30, 0, 24, [0, 10, 20, 30], [0, 8, 16, 24], 'produit 1', 'produit 2'), cx = 100 / 7, cy = 80 / 7;
      g.save(); g.beginPath(); g.rect(r.G, r.T, r.D - r.G, r.B - r.T); g.clip();
      [12, 60, 140, 260, 420, 620, 860].reverse().forEach(function (c, k) { /* (x-cx)² + 2(y-cy)² + (x-cx)(y-cy) = c */
        var P = []; for (var a = 0; a <= 6.3; a += .07) { var C = Math.cos(a), Z = Math.sin(a), q = Math.sqrt(c / (C * C + 2 * Z * Z + C * Z)); P.push([r.X(cx + q * C), r.Y(cy + q * Z)]); }
        g.beginPath(); P.forEach(function (p, j) { j ? g.lineTo(p[0], p[1]) : g.moveTo(p[0], p[1]); }); g.closePath(); g.fillStyle = 'rgba(79,140,215,' + (.10 * phase(u, 0, .15)) + ')'; g.fill(); g.strokeStyle = 'rgba(125,178,247,' + (.45 * phase(u, 0, .15)) + ')'; g.lineWidth = 1; g.stroke();
      });
      g.restore();
      var Q = d.p.slice(0, 26).map(function (p) { return [r.X(p[0]), r.Y(p[1])]; }), P2 = partiel(Q, Math.pow(phase(u, .15, .9), 1.6)), z = P2[P2.length - 1];
      ligne(P2, OR, 2.5); Q.slice(0, P2.length - 1).forEach(function (p) { point(p[0], p[1], 3, OR); }); point(z[0], z[1], 6, CLAIR);
      if (u > .92) mot('profit maximal', z[0] + 11, z[1] + 4, CLAIR, 'left', true);
    },
    tours: function (d, u) {
      var r = repere(0, 3, 0, 190, [[.5, 'agriculture'], [1.5, 'industrie'], [2.5, 'services']], [0, 50, 100, 150], '', 'production'), l = (r.D - r.G) / 3, m = phase(u, .05, .92) * 12, k = Math.floor(m), n = Math.min(k + 1, 12);
      [0, 1, 2].forEach(function (j) {
        for (var q = 0; q <= n; q++) {
          var bas = q ? d.X[q - 1][j] : 0, ht = d.X[q][j]; if (q === n && k < 12) ht = mel(bas, ht, doux(m - k));
          g.fillStyle = q ? 'rgba(125,178,247,' + Math.max(.22, .95 - q * .12) + ')' : OR; var a = r.Y(ht), b = r.Y(bas);
          if (b - a > .2) g.fillRect(r.X(j) + l * .2, a, l * .6, Math.max(b - a - 1, .6));
        }
        var v = mel(d.X[Math.min(k, 12)][j], d.X[n][j], k < 12 ? doux(m - k) : 1); mot(v.toFixed(0), r.X(j + .5), r.Y(v) - 7, CLAIR, 'center', true);
      });
      mot(k < 12 ? 'tour ' + k : 'équilibre', r.D, r.T - 14, OR, 'right', true);
    },
    serie: function (d, u) {
      var n = d.y.length, h = d.p.length, a1 = d.a0 + n - 1, r = repere(1970, a1 + h, -10, 34, [1980, 1990, 2000, 2010, 2020], [0, 10, 20, 30], '', 'inflation (%)');
      var P = d.y.map(function (y, k) { return [r.X(d.a0 + k), r.Y(y)]; }), f = phase(u, .62, .95) * h;
      if (f) [1.96, 1].forEach(function (c) {
        var ht = [P[n - 1]], bs = [P[n - 1]]; for (var k = 0; k < h; k++) { var w = borne(f - k); if (!w) break; var x = mel(r.X(a1 + k), r.X(a1 + k + 1), w); ht.push([x, r.Y(d.p[k] + c * d.se[k])]); bs.push([x, r.Y(d.p[k] - c * d.se[k])]); }
        g.beginPath(); ht.concat(bs.reverse()).forEach(function (p, k) { k ? g.lineTo(p[0], p[1]) : g.moveTo(p[0], p[1]); }); g.fillStyle = 'rgba(242,177,52,.22)'; g.fill();
      });
      var Q = partiel(P, phase(u, 0, .6)), z = Q[Q.length - 1]; ligne(Q, BLEU, 2.3);
      if (f) { var F = partiel([P[n - 1]].concat(d.p.map(function (y, k) { return [r.X(a1 + k + 1), r.Y(y)]; })), f / h); ligne(F, OR, 2.6); z = F[F.length - 1]; mot('prévision', r.D, r.T - 14, OR, 'right', true); }
      point(z[0], z[1], 5, CLAIR);
    },
    kmoy: function (d, u) {
      var r = repere(-5, 4.2, -3.4, 3.4, [-4, -2, 0, 2, 4], [-2, 0, 2], 'premier axe', 'second axe'), K = d.G.length, m = phase(u, .16, .97) * K, k = Math.min(Math.floor(m), K - 1), C = [BLEU, OR, VERT];
      var c = function (j) { var v = doux(borne((m - k) * 1.6 - .5)); return [r.X(mel(d.C[k][2 * j], d.C[k + 1][2 * j], v)), r.Y(mel(d.C[k][2 * j + 1], d.C[k + 1][2 * j + 1], v))]; }, Z = [c(0), c(1), c(2)];
      d.Y.forEach(function (y, n) { var q = d.G[k][n] - 1, x = r.X(y[0]), v = r.Y(y[1]); if (u > .16) { g.globalAlpha = .28; ligne([[x, v], Z[q]], C[q], 1); g.globalAlpha = 1; } point(x, v, 4.3 * phase(u, n * .002, n * .002 + .05), u > .16 ? C[q] : GRIS); });
      if (u > .12) Z.forEach(function (z, j) { g.save(); g.translate(z[0], z[1]); g.rotate(Math.PI / 4); g.fillStyle = C[j]; g.strokeStyle = '#102542'; g.lineWidth = 2; g.fillRect(-7, -7, 14, 14); g.strokeRect(-7, -7, 14, 14); g.restore(); });
      mot(u < .16 ? '48 wilayas' : u > .96 ? 'groupes stables' : 'itération ' + (k + 1), r.D, r.T - 14, CLAIR, 'right', true);
    }
  };

  /* ---------- la boucle */
  function taille() { var q = Math.min(window.devicePixelRatio || 1, 2), b = toile.getBoundingClientRect(); W = b.width; H = b.height; toile.width = W * q; toile.height = H * q; g.setTransform(q, 0, 0, q, 0, 0); image(); }
  function image() {
    var s = S[i], f = plans[i].fin, t = avance;
    texte(i, t); g.clearRect(0, 0, W, H);
    /* le tracé commence avec la dernière instruction, pour ne jamais laisser le cadre vide longtemps */
    var debut = Math.max(0, f - 900), u = borne((t - debut) / TRACE);
    if (W) T[s.type](s.d, u);
    var b = choix.children[i]; if (b) b.style.setProperty('--fait', (100 * borne(t / (debut + TRACE + POSE))).toFixed(1) + '%');
    return debut + TRACE + POSE;
  }
  function boucle(h) {
    anim = 0; if (arret || !visible) return;
    avance += Math.min(h - dernier, 60); dernier = h;
    if (avance >= image()) va((i + 1) % S.length, true);
    anim = requestAnimationFrame(boucle);
  }
  function lance() { if (!anim && !arret && visible) { dernier = performance.now(); anim = requestAnimationFrame(boucle); } }
  function va(k, auto) {
    i = k; avance = calme ? 1e6 : 0; texte.h = null; titre.textContent = 'Plots · ' + S[i].nom;
    Array.prototype.forEach.call(choix.children, function (b, n) { b.setAttribute('aria-pressed', n === k ? 'true' : 'false'); b.style.removeProperty('--fait'); });
    if (auto && choix.scrollWidth > choix.clientWidth) choix.scrollTo({ left: choix.children[k].offsetLeft - 60, behavior: 'smooth' });
    image();
  }
  function etat() { pause.innerHTML = '<span class="bi ' + (arret ? 'bi-play-fill' : 'bi-pause-fill') + '" aria-hidden="true"></span> ' + (arret ? 'Lecture' : 'Pause'); }
  S.forEach(function (s, k) {
    var b = document.createElement('button'); b.type = 'button'; b.textContent = s.nom;
    b.addEventListener('click', function () { if (!calme) arret = false; va(k); etat(); lance(); }); choix.appendChild(b);
  });
  pause.addEventListener('click', function () { if (calme) { calme = false; avance = 0; } arret = !arret; etat(); lance(); });
  if ('IntersectionObserver' in window) new IntersectionObserver(function (e) { visible = e[e.length - 1].isIntersecting; lance(); }, { threshold: .15 }).observe(racine);
  window.addEventListener('resize', taille);
  window.__studio = { va: va, pose: function (k, t) { arret = true; va(k); avance = t; image(); }, plans: plans };
  va(0); taille(); etat(); lance();
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(image);
})();
