/*
 * OFLAT / app.js  —  "Aurora Automata" experience layer
 *
 * Purely additive enhancements on top of the OCaml/js_of_ocaml app:
 *   1. A living automata node-network backdrop (Three.js, decorative).
 *   2. GSAP boot choreography + micro-interactions.
 *   3. Mobile navigation drawer.
 *   4. Intro loader dismissal, theme-aware re-tinting, accept/reject feedback.
 *
 * Everything here is defensive: if a library is missing or WebGL is absent,
 * the underlying tool keeps working untouched.
 */
(function () {
  "use strict";

  var THREE = window.THREE;
  var gsap = window.gsap;
  var reduceMotion = window.matchMedia &&
    window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  var isTouch = window.matchMedia && window.matchMedia("(hover: none)").matches;

  /* ----------------------------------------------------------------------- *
   * Small helpers
   * ----------------------------------------------------------------------- */
  function cssVar(name, fallback) {
    var v = getComputedStyle(document.documentElement).getPropertyValue(name);
    v = (v || "").trim();
    return v || fallback;
  }
  function color(name, fallback) {
    try { return new THREE.Color(cssVar(name, fallback)); }
    catch (e) { return new THREE.Color(fallback); }
  }
  function onReady(fn) {
    if (document.readyState === "complete" || document.readyState === "interactive") {
      setTimeout(fn, 0);
    } else {
      document.addEventListener("DOMContentLoaded", fn);
    }
  }

  /* ======================================================================= *
   * 1. THREE.JS  —  automata node-network + aurora backdrop
   * ======================================================================= */
  function Backdrop(canvas) {
    var renderer, scene, camera, points, lines, packets;
    var aurora, auroraMat;
    var width = 0, height = 0, dpr = 1;
    var running = false, frame = 0, energy = 0;
    var pointer = { x: 0, y: 0, tx: 0, ty: 0 };

    var COUNT = isTouch || window.innerWidth < 760 ? 64 : 108;
    var LINK_DIST = isTouch ? 150 : 175;
    var MAX_LINKS = COUNT * 6;

    var nodes = []; // {x,y,vx,vy,seed}
    var posAttr, linePos, lineCol, lineGeo;
    var sprite;
    var edgeColor = new THREE.Color("#46e0ff"); // cached; refreshed in retint()

    function makeSprite() {
      var s = 64, c = document.createElement("canvas");
      c.width = c.height = s;
      var g = c.getContext("2d");
      var grad = g.createRadialGradient(s / 2, s / 2, 0, s / 2, s / 2, s / 2);
      grad.addColorStop(0.0, "rgba(255,255,255,1)");
      grad.addColorStop(0.25, "rgba(255,255,255,0.9)");
      grad.addColorStop(0.55, "rgba(255,255,255,0.25)");
      grad.addColorStop(1.0, "rgba(255,255,255,0)");
      g.fillStyle = grad;
      g.fillRect(0, 0, s, s);
      var t = new THREE.CanvasTexture(c);
      t.needsUpdate = true;
      return t;
    }

    var AURORA_FRAG = [
      "precision highp float;",
      "varying vec2 vUv;",
      "uniform float uTime; uniform vec2 uRes;",
      "uniform vec3 uA, uB, uC, uBg; uniform float uIntensity;",
      "float hash(vec2 p){ return fract(sin(dot(p,vec2(127.1,311.7)))*43758.5453); }",
      "float noise(vec2 p){ vec2 i=floor(p), f=fract(p); f=f*f*(3.0-2.0*f);",
      "  float a=hash(i), b=hash(i+vec2(1.,0.)), c=hash(i+vec2(0.,1.)), d=hash(i+vec2(1.,1.));",
      "  return mix(mix(a,b,f.x), mix(c,d,f.x), f.y); }",
      "float fbm(vec2 p){ float v=0.0, amp=0.5; for(int i=0;i<4;i++){ v+=amp*noise(p); p*=2.02; amp*=0.5; } return v; }",
      "void main(){",
      "  vec2 uv = vUv; vec2 p = uv*2.4;",
      "  float t = uTime*0.04;",
      "  vec2 warp = vec2(fbm(p+t), fbm(p-t+5.2));",
      "  float n1 = fbm(p*1.3 + warp*1.7 + t);",
      "  float n2 = fbm(p*0.8 - warp*1.2 - t*0.7);",
      "  vec3 col = uBg;",
      "  col = mix(col, uA, smoothstep(0.25,0.95,n1)*0.55*uIntensity);",
      "  col = mix(col, uB, smoothstep(0.35,1.0,n2)*0.40*uIntensity);",
      "  col = mix(col, uC, smoothstep(0.55,1.0,n1*n2)*0.30*uIntensity);",
      "  float vig = smoothstep(1.25,0.25, length(uv-0.5)*1.7);",
      "  col = mix(uBg, col, vig);",
      "  gl_FragColor = vec4(col, 1.0);",
      "}"
    ].join("\n");
    var AURORA_VERT = "varying vec2 vUv; void main(){ vUv=uv; gl_Position=vec4(position,1.0); }";

    function init() {
      renderer = new THREE.WebGLRenderer({ canvas: canvas, antialias: false, alpha: false, powerPreference: "low-power" });
      dpr = Math.min(window.devicePixelRatio || 1, 1.5);
      renderer.setPixelRatio(dpr);
      scene = new THREE.Scene();
      camera = new THREE.OrthographicCamera(-1, 1, 1, -1, 0, 1);

      // aurora fullscreen plane
      auroraMat = new THREE.ShaderMaterial({
        vertexShader: AURORA_VERT, fragmentShader: AURORA_FRAG, depthTest: false, depthWrite: false,
        uniforms: {
          uTime: { value: 0 }, uRes: { value: new THREE.Vector2(1, 1) }, uIntensity: { value: 1 },
          uA: { value: color("--primary", "#46e0ff") },
          uB: { value: color("--accent", "#b49bff") },
          uC: { value: color("--accent-2", "#6ff0c4") },
          uBg: { value: color("--bg", "#070a14") }
        }
      });
      aurora = new THREE.Mesh(new THREE.PlaneGeometry(2, 2), auroraMat);
      aurora.frustumCulled = false;
      scene.add(aurora);

      // a second pixel-space scene for nodes/edges
      sprite = makeSprite();
      buildNodes();
      retint();
      resize();
      window.addEventListener("resize", resize, { passive: true });
      if (!isTouch) window.addEventListener("pointermove", onPointer, { passive: true });

      document.addEventListener("visibilitychange", function () {
        if (document.hidden) stop(); else start();
      });
      var io = ("IntersectionObserver" in window) ? new IntersectionObserver(function (es) {
        es.forEach(function (e) { e.isIntersecting ? start() : stop(); });
      }) : null;
      if (io) io.observe(canvas);

      start();
      if (reduceMotion) { renderOnce(); stop(); }
    }

    // pixel-space group living inside the ortho camera via a scaled object
    var group;
    function buildNodes() {
      group = new THREE.Group();
      scene.add(group);
      var i, geo = new THREE.BufferGeometry();
      var pos = new Float32Array(COUNT * 3);
      var col = new Float32Array(COUNT * 3);
      nodes.length = 0;
      var cA = color("--primary", "#46e0ff"), cB = color("--accent", "#b49bff");
      for (i = 0; i < COUNT; i++) {
        var n = { x: Math.random(), y: Math.random(), vx: 0, vy: 0, seed: Math.random() * 1000 };
        nodes.push(n);
        pos[i * 3] = 0; pos[i * 3 + 1] = 0; pos[i * 3 + 2] = 0;
        var c = (i % 7 === 0) ? cB : cA;
        col[i * 3] = c.r; col[i * 3 + 1] = c.g; col[i * 3 + 2] = c.b;
      }
      posAttr = new THREE.BufferAttribute(pos, 3);
      geo.setAttribute("position", posAttr);
      geo.setAttribute("color", new THREE.BufferAttribute(col, 3));
      var mat = new THREE.PointsMaterial({
        size: isTouch ? 12 : 15, map: sprite, vertexColors: true,
        transparent: true, depthTest: false, depthWrite: false,
        blending: THREE.AdditiveBlending, sizeAttenuation: false
      });
      points = new THREE.Points(geo, mat);
      points.frustumCulled = false;
      group.add(points);

      // edges
      lineGeo = new THREE.BufferGeometry();
      linePos = new Float32Array(MAX_LINKS * 2 * 3);
      lineCol = new Float32Array(MAX_LINKS * 2 * 3);
      lineGeo.setAttribute("position", new THREE.BufferAttribute(linePos, 3).setUsage(THREE.DynamicDrawUsage));
      lineGeo.setAttribute("color", new THREE.BufferAttribute(lineCol, 3).setUsage(THREE.DynamicDrawUsage));
      var lmat = new THREE.LineBasicMaterial({ vertexColors: true, transparent: true, opacity: 0.5, depthTest: false, blending: THREE.AdditiveBlending });
      lines = new THREE.LineSegments(lineGeo, lmat);
      lines.frustumCulled = false;
      group.add(lines);

      // packets (firing transitions)
      var pcount = isTouch ? 4 : 7;
      var pgeo = new THREE.BufferGeometry();
      var ppos = new Float32Array(pcount * 3);
      pgeo.setAttribute("position", new THREE.BufferAttribute(ppos, 3).setUsage(THREE.DynamicDrawUsage));
      var pmat = new THREE.PointsMaterial({ size: isTouch ? 9 : 11, map: sprite, color: color("--accent-2", "#6ff0c4"), transparent: true, depthTest: false, depthWrite: false, blending: THREE.AdditiveBlending, sizeAttenuation: false });
      packets = new THREE.Points(pgeo, pmat);
      packets.frustumCulled = false;
      packets.userData.list = [];
      for (var k = 0; k < pcount; k++) packets.userData.list.push(newPacket());
      group.add(packets);
    }

    function newPacket() {
      var a = (Math.random() * COUNT) | 0, b = (Math.random() * COUNT) | 0;
      return { a: a, b: b, t: Math.random(), speed: 0.004 + Math.random() * 0.006 };
    }

    function retint() {
      if (!auroraMat || !THREE) return;
      // Read all custom properties from ONE getComputedStyle pass (theme changes are rare).
      var rs = getComputedStyle(document.documentElement);
      var v = function (n, fb) { var s = (rs.getPropertyValue(n) || "").trim(); return s || fb; };
      var col = function (n, fb) { try { return new THREE.Color(v(n, fb)); } catch (e) { return new THREE.Color(fb); } };
      var cP = col("--primary", "#46e0ff"), cAcc = col("--accent", "#b49bff"), cMint = col("--accent-2", "#6ff0c4");
      auroraMat.uniforms.uA.value = cP;
      auroraMat.uniforms.uB.value = cAcc;
      auroraMat.uniforms.uC.value = cMint;
      auroraMat.uniforms.uBg.value = col("--bg", "#070a14");
      var theme = document.documentElement.getAttribute("data-theme");
      var light = theme === "light" ||
        (!theme && window.matchMedia && window.matchMedia("(prefers-color-scheme: light)").matches);
      auroraMat.uniforms.uIntensity.value = light ? 0.62 : 1.0;
      edgeColor = cP;
      if (points) {
        var colAttr = points.geometry.getAttribute("color");
        for (var i = 0; i < COUNT; i++) {
          var c = (i % 7 === 0) ? cAcc : cP;
          colAttr.setXYZ(i, c.r, c.g, c.b);
        }
        colAttr.needsUpdate = true;
      }
      if (packets) packets.material.color = cMint;
    }

    function resize() {
      width = window.innerWidth; height = window.innerHeight;
      renderer.setSize(width, height, false);
      if (auroraMat) auroraMat.uniforms.uRes.value.set(width, height);
      // map nodes group to clip space [-1,1] with pixel coordinates handled in update
    }

    function onPointer(e) { pointer.tx = (e.clientX / width - 0.5); pointer.ty = -(e.clientY / height - 0.5); }

    function update(dt) {
      frame++;
      auroraMat.uniforms.uTime.value += dt;
      energy *= 0.94;
      pointer.x += (pointer.tx - pointer.x) * 0.05;
      pointer.y += (pointer.ty - pointer.y) * 0.05;

      var t = auroraMat.uniforms.uTime.value;
      var px = posAttr.array;
      var i;
      // drift nodes on a slow flow field, keep within [0,1]
      for (i = 0; i < COUNT; i++) {
        var n = nodes[i];
        var fx = Math.sin((n.y * 3.1 + t * 0.25 + n.seed)) * 0.00035;
        var fy = Math.cos((n.x * 2.7 - t * 0.22 + n.seed)) * 0.00035;
        n.x += fx + (energy * 0.0006 * Math.sin(n.seed));
        n.y += fy;
        if (n.x < 0) n.x += 1; else if (n.x > 1) n.x -= 1;
        if (n.y < 0) n.y += 1; else if (n.y > 1) n.y -= 1;
        // to clip space, with mild parallax
        var sx = (n.x - 0.5) * 2.0 + pointer.x * 0.05;
        var sy = (n.y - 0.5) * 2.0 + pointer.y * 0.05;
        px[i * 3] = sx; px[i * 3 + 1] = sy; px[i * 3 + 2] = 0;
      }
      posAttr.needsUpdate = true;

      // rebuild edges every 2nd frame
      if (frame % 2 === 0) buildEdges();

      // packets
      if (!reduceMotion) {
        var ppos = packets.geometry.getAttribute("position");
        var list = packets.userData.list;
        for (i = 0; i < list.length; i++) {
          var p = list[i];
          p.t += p.speed * (1 + energy * 2);
          if (p.t >= 1) { list[i] = newPacket(); p = list[i]; }
          var a = p.a * 3, b = p.b * 3;
          ppos.setXYZ(i,
            px[a] + (px[b] - px[a]) * p.t,
            px[a + 1] + (px[b + 1] - px[a + 1]) * p.t, 0);
        }
        ppos.needsUpdate = true;
      }

      // subtle whole-cloud rotation
      group.rotation.z = Math.sin(t * 0.03) * 0.02;
    }

    function buildEdges() {
      var px = posAttr.array;
      var cA = edgeColor; // cached (no per-frame getComputedStyle / allocation)
      // distance threshold in clip-space (approx using pixel LINK_DIST)
      var thr = (LINK_DIST / Math.max(width, height)) * 2.0;
      var thr2 = thr * thr;
      var li = 0, max = MAX_LINKS * 2;
      for (var i = 0; i < COUNT; i++) {
        for (var j = i + 1; j < COUNT; j++) {
          var dx = px[i * 3] - px[j * 3], dy = px[i * 3 + 1] - px[j * 3 + 1];
          var d2 = dx * dx + dy * dy;
          if (d2 < thr2) {
            if (li >= max) break;
            var a = 1 - Math.sqrt(d2) / thr; // 0..1
            var k = li * 3;
            linePos[k] = px[i * 3]; linePos[k + 1] = px[i * 3 + 1]; linePos[k + 2] = 0;
            linePos[k + 3] = px[j * 3]; linePos[k + 4] = px[j * 3 + 1]; linePos[k + 5] = 0;
            var br = a * (0.5 + energy);
            lineCol[k] = cA.r * br; lineCol[k + 1] = cA.g * br; lineCol[k + 2] = cA.b * br;
            lineCol[k + 3] = cA.r * br; lineCol[k + 4] = cA.g * br; lineCol[k + 5] = cA.b * br;
            li += 2;
          }
        }
        if (li >= max) break;
      }
      lineGeo.setDrawRange(0, li);
      lineGeo.getAttribute("position").needsUpdate = true;
      lineGeo.getAttribute("color").needsUpdate = true;
    }

    var last = 0, slow = 0, degraded = false;
    function loop(now) {
      if (!running) return;
      var dt = Math.min((now - last) / 1000, 0.05) || 0.016;
      last = now;
      // Adaptive quality: if we sustain <30fps, drop to DPR 1 once and lighten edges.
      if (!degraded) {
        if (dt > 0.034) { if (++slow > 36) { degraded = true; renderer.setPixelRatio(1); MAX_LINKS = (COUNT * 4) | 0; } }
        else if (slow > 0) slow--;
      }
      update(dt);
      renderer.render(scene, camera);
      requestAnimationFrame(loop);
    }
    function renderOnce() { update(0.016); renderer.render(scene, camera); }
    function start() { if (running) return; running = true; last = performance.now(); requestAnimationFrame(loop); }
    function stop() { running = false; }

    try { init(); }
    catch (e) { try { canvas.style.display = "none"; } catch (_) {} return null; }

    return {
      retint: retint,
      pulse: function () { energy = Math.min(energy + 1.4, 2.5); }
    };
  }

  /* ======================================================================= *
   * 2. GSAP boot choreography + micro-interactions
   * ======================================================================= */
  var titleObserver = null;
  function observeTitle(el) {
    if (!el || titleObserver) return;
    titleObserver = new MutationObserver(function () { splitTitleReveal(el); });
    titleObserver.observe(el, { childList: true, characterData: true, subtree: true });
  }
  function splitTitleReveal(el) {
    if (!el || !gsap || reduceMotion) return;
    var text = (el.textContent || "").trim();
    if (!text || el.dataset.split === text) return;
    el.dataset.split = text;
    // Disconnect while we rewrite the DOM so our own mutation doesn't re-trigger us.
    if (titleObserver) titleObserver.disconnect();
    el.innerHTML = "";
    var wrap = document.createElement("span");
    wrap.style.display = "inline-block"; wrap.style.overflow = "hidden"; wrap.style.verticalAlign = "bottom";
    var inner = document.createElement("span");
    inner.style.display = "inline-block";
    inner.textContent = text;
    wrap.appendChild(inner);
    el.appendChild(wrap);
    if (titleObserver) titleObserver.observe(el, { childList: true, characterData: true, subtree: true });
    gsap.fromTo(inner, { yPercent: 110 }, { yPercent: 0, duration: 0.7, ease: "power3.out" });
  }

  function boot() {
    if (boot.done) return; boot.done = true;
    // dismiss loader
    var loader = document.getElementById("oflat-loader");
    if (loader) {
      setTimeout(function () {
        loader.classList.add("is-hidden");
        setTimeout(function () { if (loader.parentNode) loader.parentNode.removeChild(loader); }, 600);
      }, reduceMotion ? 150 : 650);
    }
    if (!gsap || reduceMotion) return;

    // stagger sidebar control rows
    var rows = document.querySelectorAll(".sidenav > .tooltip, .sidenav > .tooltip4, .sidenav > div#oflat, .sidenav > hr, .sidenav > #server, .sidenav > #examplesServer, .sidenav > #themeControlSlot, .sidenav > div");
    if (rows.length) {
      gsap.from(rows, { y: 14, opacity: 0, duration: 0.5, ease: "power3.out", stagger: 0.035, clearProps: "transform,opacity" });
    }
    gsap.from("#mainBar", { y: -10, opacity: 0, duration: 0.5, ease: "power3.out" });
    gsap.from("#Box1", { opacity: 0, scale: 0.99, duration: 0.5, ease: "power2.out", delay: 0.1, clearProps: "transform,opacity", transformOrigin: "50% 40%" });
    splitTitleReveal(document.getElementById("mainTitle"));
  }

  /* ---- example chip type dots ------------------------------------------- */
  var TYPE_COLORS = {
    dfa: "--primary", nfa: "--primary", fa: "--primary", fe: "--primary",
    re: "--accent", cfg: "--accent-2", exer: "--amber", tm: "--amber"
  };
  function decorateChips() {
    var chips = document.querySelectorAll("#examplesServer button");
    chips.forEach(function (b) {
      var name = (b.textContent || "").trim().toLowerCase();
      var key = Object.keys(TYPE_COLORS).filter(function (k) { return name.indexOf(k) === 0; })
        .sort(function (a, c) { return c.length - a.length; })[0];
      var token = TYPE_COLORS[key] || "--muted";
      b.style.setProperty("--dot", cssVar(token, "#94a2c6"));
    });
  }

  /* ======================================================================= *
   * 3. Mobile navigation drawer
   * ======================================================================= */
  function wireDrawer() {
    var toggle = document.getElementById("navToggle");
    var scrim = document.getElementById("navScrim");
    var body = document.body;
    function open() { body.classList.add("nav-open"); if (toggle) toggle.setAttribute("aria-expanded", "true"); }
    function close() { body.classList.remove("nav-open"); if (toggle) toggle.setAttribute("aria-expanded", "false"); }
    function toggleFn() { body.classList.contains("nav-open") ? close() : open(); }
    if (toggle) toggle.addEventListener("click", toggleFn);
    if (scrim) scrim.addEventListener("click", close);
    document.addEventListener("keydown", function (e) { if (e.key === "Escape") close(); });
    // Reaching desktop width must clear the drawer state so the scrim can't trap clicks.
    window.addEventListener("resize", function () {
      if (window.innerWidth > 860 && body.classList.contains("nav-open")) close();
    }, { passive: true });
    // close after picking something inside the drawer (mobile only)
    var nav = document.getElementById("appSidenav");
    if (nav) nav.addEventListener("click", function (e) {
      if (window.innerWidth > 860) return;
      var t = e.target;
      if (t && (t.tagName === "BUTTON" || t.closest && t.closest("button"))) {
        if (t.id === "navToggle") return;
        setTimeout(close, 120);
      }
    });
  }

  /* ======================================================================= *
   * 4. Observers — theme retint, accept/reject pulse, title re-reveal
   * ======================================================================= */
  function wireObservers(backdrop) {
    // theme changes -> retint backdrop
    new MutationObserver(function () {
      if (backdrop) backdrop.retint();
    }).observe(document.documentElement, { attributes: true, attributeFilter: ["data-theme"] });

    // main title re-reveal on model switch (observer disconnects during our own writes)
    observeTitle(document.getElementById("mainTitle"));

    // accept / reject feedback: watch the whole main for the semantic classes/text
    var main = document.querySelector(".main");
    if (main) {
      var lastFire = 0;
      var fire = function (kind) {
        var now = (window.performance && performance.now) ? performance.now() : +new Date();
        if (now - lastFire < 700) return; // debounce duplicate signals in one update
        lastFire = now;
        main.classList.remove("is-accepted", "is-rejected");
        void main.offsetWidth; // restart transition
        main.classList.add(kind === "ok" ? "is-accepted" : "is-rejected");
        if (backdrop && kind === "ok") backdrop.pulse();
        setTimeout(function () { main.classList.remove("is-accepted", "is-rejected"); }, 1400);
      };
      var cls = function (el) { return (el.classList && el.classList.length) ? (" " + Array.prototype.join.call(el.classList, " ") + " ") : ""; };
      new MutationObserver(function (muts) {
        for (var i = 0; i < muts.length; i++) {
          var nodes = muts[i].addedNodes; if (!nodes) continue;
          for (var j = 0; j < nodes.length; j++) {
            var el = nodes[j]; if (el.nodeType !== 1) continue;
            var c = cls(el);
            var txt = (el.textContent || "");
            var shortTxt = txt.length <= 80 ? txt : "";
            // Reject FIRST so "not accepted" can never read as accepted.
            if (/\b(wordRejected|wrong|error)\b/.test(c) || /\b(rejected|not accepted)\b/i.test(shortTxt)) { fire("no"); return; }
            if (/\b(wordAccepted|right|correct)\b/.test(c) || /\baccepted\b/i.test(shortTxt)) { fire("ok"); return; }
          }
        }
      }).observe(main, { childList: true, subtree: true });
    }

    // decorate chips whenever the examples list (re)populates
    var ex = document.getElementById("examplesServer");
    if (ex) {
      decorateChips();
      new MutationObserver(decorateChips).observe(ex, { childList: true });
    }
  }

  /* ======================================================================= *
   * Bootstrap
   * ======================================================================= */
  var backdrop = null;
  onReady(function () {
    var canvas = document.getElementById("bg-canvas");
    if (canvas && THREE) backdrop = Backdrop(canvas);
    wireDrawer();
  });

  // The OCaml app populates the DOM on window 'load' (body onload="startup()").
  // Run boot/observers after that, with a couple of safety re-runs for async fills.
  function afterApp() {
    decorateChips();
    boot();
    wireObservers(backdrop);
  }
  window.addEventListener("load", function () {
    setTimeout(afterApp, 60);
    setTimeout(function () { decorateChips(); splitTitleReveal(document.getElementById("mainTitle")); }, 500);
  });
})();
