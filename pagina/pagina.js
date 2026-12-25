/* Página do curso: tema, navegação, contagem regressiva, próxima aula e tabuleiro de Galton. */
(function () {
  "use strict";
  var raiz = document.documentElement;
  raiz.classList.remove("sem-js");
  var semMovimento = window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  /* ---------- tema claro/escuro ---------- */
  var botao = document.querySelector(".botao-tema");
  if (botao) {
    botao.addEventListener("click", function () {
      var novo = raiz.getAttribute("data-tema") === "escuro" ? "claro" : "escuro";
      raiz.setAttribute("data-tema", novo);
      try { localStorage.setItem("tema-mprob", novo); } catch (e) {}
      if (window.galtonRedesenha) window.galtonRedesenha();
    });
  }

  /* ---------- entrada suave e seção ativa ---------- */
  var revelar = document.querySelectorAll(".revela");
  var links = document.querySelectorAll(".barra nav a");
  if ("IntersectionObserver" in window) {
    var obs = new IntersectionObserver(function (es) {
      es.forEach(function (e) { if (e.isIntersecting) { e.target.classList.add("visivel"); obs.unobserve(e.target); } });
    }, { rootMargin: "0px 0px -8% 0px" });
    revelar.forEach(function (el) { obs.observe(el); });
    var secoes = document.querySelectorAll("section[id]");
    var obsSec = new IntersectionObserver(function (es) {
      es.forEach(function (e) {
        if (!e.isIntersecting) return;
        links.forEach(function (a) { a.classList.toggle("ativo", a.getAttribute("href") === "#" + e.target.id); });
      });
    }, { rootMargin: "-45% 0px -50% 0px" });
    secoes.forEach(function (s) { obsSec.observe(s); });
  } else {
    revelar.forEach(function (el) { el.classList.add("visivel"); });
  }

  /* ---------- datas: contagem regressiva e próxima aula ---------- */
  function data(iso) { var p = iso.split("-"); return new Date(+p[0], +p[1] - 1, +p[2]); }
  var hoje = new Date(); hoje.setHours(0, 0, 0, 0);
  var cont = document.querySelector(".contagem");
  if (cont) {
    var ini = data(cont.dataset.inicio), fim = data(cont.dataset.fim);
    var num = cont.querySelector(".numero"), txt = cont.querySelector(".texto");
    var dia = 864e5;
    if (hoje < ini) {
      var n = Math.round((ini - hoje) / dia);
      num.textContent = n;
      txt.textContent = (n === 1 ? "dia" : "dias") + " para o início das aulas, em 15 de março de 2027";
    } else if (hoje <= fim) {
      var semanas = Math.ceil((fim - ini + dia) / (7 * dia));
      num.textContent = Math.floor((hoje - ini) / (7 * dia)) + 1;
      txt.textContent = "ª semana de " + semanas + " do semestre 2027.1";
    } else {
      num.textContent = "✓";
      txt.textContent = "Semestre 2027.1 encerrado. Obrigado pela turma!";
    }
  }
  var sessoes = document.querySelectorAll(".sessao[data-data]");
  var marcada = false;
  sessoes.forEach(function (s) {
    var d = data(s.dataset.data);
    if (d < hoje) s.classList.add("passada");
    else if (!marcada && !s.classList.contains("feriado")) {
      s.classList.add("proxima"); marcada = true;
      var sem = s.closest(".semana"); if (sem) sem.classList.add("atual");
    }
  });

  /* ---------- tabuleiro de Galton (interativo) ---------- */
  var tela = document.getElementById("galton");
  if (!tela) return;
  var ctx = tela.getContext("2d");
  var $ = function (id) { return document.getElementById(id); };
  var contador = $("galton-n"), modelo = $("g-modelo");
  var LINHAS = 12, P = 0.5, LIMITE = 4000;
  var L, A, dpr, passoX, passoY, topo, baseCaixas, alturaCaixas;
  var bolas = [], contagem, total = 0, ultimo = 0, rodando = !semMovimento, fila = 0;
  var pmf, pmax;
  var virgula = function (x, d) { return x.toFixed(d).replace(".", ","); };

  function configurar() {
    bolas = []; total = 0; fila = 0;
    contagem = new Array(LINHAS + 1).fill(0);
    pmf = []; var c = 1;
    for (var k = 0; k <= LINHAS; k++) {
      pmf.push(c * Math.pow(P, k) * Math.pow(1 - P, LINHAS - k));
      c = c * (LINHAS - k) / (k + 1);
    }
    var m = LINHAS * P, v = LINHAS * P * (1 - P);
    pmax = Math.max(Math.max.apply(null, pmf), 1 / Math.sqrt(2 * Math.PI * v));
    if (modelo) modelo.textContent = "Binomial(" + LINHAS + "; " + virgula(P, 2) + ") ≈ Normal(" +
      virgula(m, 1) + "; " + virgula(v, 2) + ")";
    medir();
  }
  function cor(nome) { return getComputedStyle(raiz).getPropertyValue(nome).trim(); }
  function medir() {
    dpr = Math.min(window.devicePixelRatio || 1, 2);
    var r = tela.getBoundingClientRect();
    L = r.width; A = r.width * 4.4 / 5;
    tela.width = Math.round(L * dpr); tela.height = Math.round(A * dpr);
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    passoX = L / (Math.max(LINHAS, 8) + 2);
    topo = A * 0.06;
    passoY = (A * 0.5) / LINHAS;
    baseCaixas = A * 0.97;
    alturaCaixas = baseCaixas - (topo + passoY * LINHAS + A * 0.05);
  }
  function xPino(linha, k) { return L / 2 + (k - linha / 2) * passoX; }
  function altura(frac) { return alturaCaixas * frac / pmax * 0.92; }

  function nova() {
    var caminho = []; for (var i = 0; i < LINHAS; i++) caminho.push(Math.random() < P ? 1 : 0);
    bolas.push({ caminho: caminho, t: 0, v: (0.045 + Math.random() * 0.02) * 12 / LINHAS });
  }
  function posicao(b) {
    var t = Math.min(b.t, LINHAS + 1), i = Math.floor(t), f = t - i, k = 0;
    for (var j = 0; j < Math.min(i, LINHAS); j++) k += b.caminho[j];
    if (i >= LINHAS) {
      var y0 = topo + LINHAS * passoY, y1 = baseCaixas - altura(contagem[k] / Math.max(total, 1)) - 4;
      return { x: xPino(LINHAS, k), y: y0 + (Math.max(y1, y0) - y0) * Math.min(1, f * 1.4) };
    }
    var xa = xPino(i, k), xb = xPino(i + 1, k + b.caminho[i]);
    var e = f * f * (3 - 2 * f);
    return { x: xa + (xb - xa) * e, y: topo + (i + f) * passoY - Math.sin(Math.PI * f) * passoY * 0.35 };
  }
  function roundRect(x, y, w, h, r) {
    r = Math.max(0, Math.min(r, h / 2, w / 2)); ctx.beginPath();
    ctx.moveTo(x + r, y); ctx.lineTo(x + w - r, y); ctx.quadraticCurveTo(x + w, y, x + w, y + r);
    ctx.lineTo(x + w, y + h); ctx.lineTo(x, y + h); ctx.lineTo(x, y + r); ctx.quadraticCurveTo(x, y, x + r, y); ctx.closePath();
  }
  function desenha() {
    var esm = cor("--esm"), brilho = cor("--esm-brilho"), linha = cor("--linha"), tinta3 = cor("--tinta-3"),
        menta = cor("--menta"), tinta2 = cor("--tinta-2");
    ctx.clearRect(0, 0, L, A);
    ctx.fillStyle = tinta3; ctx.globalAlpha = 0.55;
    var rp = Math.max(1.4, Math.min(passoX, passoY) * 0.08);
    for (var i = 0; i < LINHAS; i++) for (var k = 0; k <= i; k++) {
      ctx.beginPath(); ctx.arc(xPino(i, k), topo + i * passoY + passoY * 0.5, rp, 0, 6.283); ctx.fill();
    }
    ctx.globalAlpha = 1;
    var largura = passoX * 0.78, n = Math.max(total, 1);
    if (total > 0) for (var c = 0; c <= LINHAS; c++) {
      var h = altura(contagem[c] / n); if (h <= 0) continue;
      var x = xPino(LINHAS, c), g = ctx.createLinearGradient(0, baseCaixas - h, 0, baseCaixas);
      g.addColorStop(0, esm); g.addColorStop(1, menta); ctx.fillStyle = g;
      roundRect(x - largura / 2, baseCaixas - h, largura, h, 4); ctx.fill();
    }
    ctx.strokeStyle = linha; ctx.lineWidth = 1; ctx.beginPath();
    ctx.moveTo(xPino(LINHAS, 0) - passoX / 2, baseCaixas + 0.5); ctx.lineTo(xPino(LINHAS, LINHAS) + passoX / 2, baseCaixas + 0.5); ctx.stroke();
    var m = LINHAS * P, v = LINHAS * P * (1 - P);
    ctx.save(); ctx.setLineDash([5, 5]); ctx.strokeStyle = tinta2; ctx.lineWidth = 1.5; ctx.beginPath();
    for (var s = 0; s <= 240; s++) {
      var u = -0.6 + s * (LINHAS + 1.2) / 240;
      var dens = Math.exp(-Math.pow(u - m, 2) / (2 * v)) / Math.sqrt(2 * Math.PI * v);
      var px = xPino(LINHAS, 0) + u * passoX, py = baseCaixas - altura(dens);
      if (s === 0) ctx.moveTo(px, py); else ctx.lineTo(px, py);
    }
    ctx.stroke(); ctx.restore();
    var raio = Math.max(2.2, Math.min(passoX * 0.16, passoY * 0.3));
    ctx.shadowColor = brilho; ctx.shadowBlur = 10; ctx.fillStyle = esm;
    bolas.forEach(function (b) { var p = posicao(b); ctx.beginPath(); ctx.arc(p.x, p.y, raio, 0, 6.283); ctx.fill(); });
    ctx.shadowBlur = 0;
    if (contador) contador.textContent = total.toLocaleString("pt-BR");
  }

  var animando = false, visivel = true;
  function quadro(ts) {
    var dt = Math.min(48, ts - (ultimo || ts)); ultimo = ts;
    if (rodando && total + bolas.length < LIMITE && Math.random() < 0.55) {
      var lote = total < 150 ? 1 : (total < 800 ? 2 : 3);
      for (var q = 0; q < lote; q++) nova();
    }
    if (fila > 0) { var solta = Math.min(fila, 4); for (var r = 0; r < solta; r++) nova(); fila -= solta; }
    for (var i = bolas.length - 1; i >= 0; i--) {
      var b = bolas[i]; b.t += b.v * dt / 16 * (b.t < LINHAS ? 1 : 1.5);
      if (b.t >= LINHAS + 1) {
        var k = 0; for (var j = 0; j < LINHAS; j++) k += b.caminho[j];
        contagem[k]++; total++; bolas.splice(i, 1);
      }
    }
    desenha();
    var ativo = bolas.length > 0 || fila > 0 || (rodando && total < LIMITE);
    if (ativo && visivel) requestAnimationFrame(quadro); else { animando = false; ultimo = 0; }
  }
  function acorda() { if (!animando && visivel) { animando = true; ultimo = 0; requestAnimationFrame(quadro); } }

  var bPlay = $("g-play"), sN = $("g-n"), sP = $("g-p");
  function rotuloPlay() { if (bPlay) { bPlay.textContent = rodando ? "Pausar" : "Soltar"; bPlay.setAttribute("aria-pressed", String(!rodando)); } }
  if (bPlay) bPlay.addEventListener("click", function () { rodando = !rodando; rotuloPlay(); acorda(); });
  if ($("g-mais")) $("g-mais").addEventListener("click", function () { fila += 100; acorda(); });
  if ($("g-zero")) $("g-zero").addEventListener("click", function () { configurar(); desenha(); acorda(); });
  tela.addEventListener("click", function () { fila += 25; acorda(); });
  if (sN) sN.addEventListener("input", function () { LINHAS = +sN.value; $("g-n-v").textContent = LINHAS; configurar(); desenha(); acorda(); });
  if (sP) sP.addEventListener("input", function () { P = +sP.value; $("g-p-v").textContent = virgula(P, 2); configurar(); desenha(); acorda(); });

  window.galtonRedesenha = function () { desenha(); };
  window.addEventListener("resize", function () { medir(); desenha(); });
  configurar(); rotuloPlay();
  if (semMovimento) { // mostra o histograma esperado; o usuário pode soltar bolas
    total = 1000; for (var c = 0; c <= LINHAS; c++) contagem[c] = Math.round(pmf[c] * total);
  }
  desenha();
  if ("IntersectionObserver" in window) {
    new IntersectionObserver(function (es) { visivel = es[0].isIntersecting; if (visivel) acorda(); }).observe(tela);
  }
  acorda();
})();
