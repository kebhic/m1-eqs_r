// Compose l'archive dans le navigateur : on prend les fichiers du site, on les range dans un .zip, on l'enregistre.
// Le site n'a donc pas à garder une deuxième copie de chaque PDF. Liste des fichiers : paquets.js.
(function () {
  var zone = document.getElementById("paquets"); if (!zone || !window.PAQUETS) return;
  var genres = [["manuel", "Manuels PDF"], ["clair", "Beamers clairs"], ["sombre", "Beamers sombres"], ["anime", "Présentations animées"], ["donnees", "Données"]];
  var groupes = [["eco", "Économétrie, micro et macroéconomie"], ["cours", "Le cours de R"], ["autres", "Les autres rubriques"]];
  var mo = function (o) { var m = o / 1048576; return (m < 10 ? m.toFixed(1).replace(".", ",") : Math.round(m)) + " Mo"; };
  var h = function (t, texte, parent, classe) { var e = document.createElement(t); if (texte) e.textContent = texte; if (classe) e.className = classe; if (parent) parent.appendChild(e); return e; };
  var coche = function (parent, texte, valeur, oui) { var l = h("label", "", parent), c = h("input", "", l); c.type = "checkbox"; c.checked = oui; c.value = valeur; h("span", texte, l); return c; };

  var fg = h("fieldset", "", zone, "pq-genres"); h("legend", "Quels documents ?", fg);
  var cg = genres.map(function (g) { return coche(fg, g[1], g[0], true); });
  var cr = [];
  groupes.forEach(function (g) {
    var f = h("fieldset", "", zone, "pq-rubriques"); h("legend", g[1], f);
    var miens = window.PAQUETS.filter(function (p) { return p.groupe === g[0]; }).map(function (p) { var c = coche(f, p.titre, p.cle, g[0] === "eco"); c.taille = h("span", "", c.parentNode, "pq-taille"); c.paquet = p; cr.push(c); return c; });
    var b = h("button", "", f, "pq-tous"); b.type = "button";
    b.maj = function () { b.textContent = miens.every(function (c) { return c.checked; }) ? "Tout décocher" : "Tout cocher"; };
    b.onclick = function () { var v = !miens.every(function (c) { return c.checked; }); miens.forEach(function (c) { c.checked = v; }); maj(); };
    f.maj = b.maj;
  });
  var pied = h("div", "", zone, "pq-pied"), bouton = h("button", "", pied, "pq-bouton"); bouton.type = "button";
  var etat = h("p", "", pied, "pq-etat"); etat.setAttribute("role", "status");
  var enCours = null;

  function retenus(p) { var g = cg.filter(function (c) { return c.checked; }).map(function (c) { return c.value; }); return p.fichiers.filter(function (f) { return g.indexOf(f[1]) >= 0; }); }
  function poids(l) { return l.reduce(function (s, f) { return s + f[2]; }, 0); }
  function choix() { return [].concat.apply([], cr.filter(function (c) { return c.checked; }).map(function (c) { return retenus(c.paquet); })); }
  function maj() {
    cr.forEach(function (c) { var o = poids(retenus(c.paquet)); c.taille.textContent = o ? mo(o) : "rien"; });
    zone.querySelectorAll(".pq-rubriques").forEach(function (f) { f.maj(); });
    var l = choix(); bouton.disabled = !l.length;
    bouton.textContent = l.length ? "Télécharger " + l.length + (l.length > 1 ? " fichiers" : " fichier") + " (" + mo(poids(l)) + ")" : "Cochez au moins une rubrique";
  }
  zone.addEventListener("change", function () { etat.textContent = ""; maj(); });

  var table = new Uint32Array(256); for (var n = 0; n < 256; n++) { var c = n; for (var k = 0; k < 8; k++) c = c & 1 ? 0xEDB88320 ^ (c >>> 1) : c >>> 1; table[n] = c >>> 0; }
  function crc32(o) { var c = 0xFFFFFFFF; for (var i = 0; i < o.length; i++) c = table[(c ^ o[i]) & 255] ^ (c >>> 8); return (c ^ 0xFFFFFFFF) >>> 0; }
  function entete(signature, champs) { var t = champs.reduce(function (s, x) { return s + x[0]; }, 4), v = new DataView(new ArrayBuffer(t)), p = 4; v.setUint32(0, signature, true); champs.forEach(function (x) { x[0] === 2 ? v.setUint16(p, x[1], true) : v.setUint32(p, x[1], true); p += x[0]; }); return v.buffer; }

  async function composer(liste, stop) {
    var morceaux = [], index = [], place = 0, total = poids(liste), fait = 0, d = new Date();
    var heure = d.getHours() << 11 | d.getMinutes() << 5 | d.getSeconds() >> 1, jour = d.getFullYear() - 1980 << 9 | d.getMonth() + 1 << 5 | d.getDate();
    for (var i = 0; i < liste.length; i++) {
      var f = liste[i]; etat.textContent = "Fichier " + (i + 1) + " sur " + liste.length + ", " + Math.round(100 * fait / total) + " %";
      var r = await fetch(encodeURI(f[0]), { signal: stop }); if (!r.ok) throw new Error(f[0]);
      var o = new Uint8Array(await r.arrayBuffer()), nom = new TextEncoder().encode(f[0]), s = crc32(o);
      // 0x0800 : noms en UTF-8 ; méthode 0 : sans compression, les PDF sont déjà compressés
      var communs = [[2, 0x0800], [2, 0], [2, heure], [2, jour], [4, s], [4, o.length], [4, o.length], [2, nom.length], [2, 0]];
      morceaux.push(entete(0x04034b50, [[2, 20]].concat(communs)), nom, new Blob([o]));
      index.push(entete(0x02014b50, [[2, 20], [2, 20]].concat(communs, [[2, 0], [2, 0], [2, 0], [4, 0], [4, place]])), nom);
      place += 30 + nom.length + o.length; fait += f[2];
    }
    var ti = index.reduce(function (s, x) { return s + x.byteLength; }, 0);
    return new Blob(morceaux.concat(index, [entete(0x06054b50, [[2, 0], [2, 0], [2, liste.length], [2, liste.length], [4, ti], [4, place], [2, 0]])]), { type: "application/zip" });
  }

  bouton.onclick = async function () {
    if (enCours) { enCours.abort(); return; }
    var liste = choix(); enCours = new AbortController(); bouton.textContent = "Arrêter";
    zone.querySelectorAll("fieldset").forEach(function (f) { f.disabled = true; });
    var fin;
    try {
      var b = await composer(liste, enCours.signal), a = document.createElement("a"); a.href = URL.createObjectURL(b);
      var seules = cr.filter(function (c) { return c.checked; }); a.download = "m1-eqs_r_" + (seules.length === 1 ? seules[0].value : "documents") + ".zip";
      document.body.appendChild(a); a.click(); a.remove(); setTimeout(function () { URL.revokeObjectURL(a.href); }, 60000);
      fin = "Archive prête : " + liste.length + " fichiers. Elle est dans vos téléchargements.";
    } catch (e) { fin = e.name === "AbortError" ? "Téléchargement arrêté." : "Un fichier n'a pas pu être lu (" + e.message + "). Vérifiez la connexion, puis recommencez avec moins de rubriques."; }
    enCours = null; zone.querySelectorAll("fieldset").forEach(function (f) { f.disabled = false; }); maj(); etat.textContent = fin;
  };
  maj();
})();
