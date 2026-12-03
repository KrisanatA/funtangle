/* funtangle: interactive function call graph of an R package */
(function () {
  "use strict";

  if (window.cytoscape && !window.__funtangleExt) {
    if (window.cytoscapeDagre) window.cytoscape.use(window.cytoscapeDagre);
    if (window.cytoscapeFcose) window.cytoscape.use(window.cytoscapeFcose);
    window.__funtangleExt = true;
  }
  // graphs bigger than this get the fast force-directed layout under "auto"
  const BIG = 250;
  // never open zoomed out further than this: labels must stay readable
  const READABLE = 0.8;

  // ---- helpers -------------------------------------------------------------
  const arr = (v) => (v == null ? [] : Array.isArray(v) ? v : [v]);
  const vals = (o) => (o == null ? [] : Array.isArray(o) ? o : Object.values(o));
  const esc = (s) =>
    String(s == null ? "" : s).replace(/[&<>"']/g, (c) => ({
      "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;"
    })[c]);
  // escape, then turn `code` into <code> and newlines into <br>
  const rich = (s) =>
    esc(s).replace(/`([^`]+)`/g, "<code>$1</code>").replace(/\n/g, "<br>");
  const h = (tag, cls, html) => {
    const e = document.createElement(tag);
    if (cls) e.className = cls;
    if (html != null) e.innerHTML = html;
    return e;
  };
  const debounce = (fn, ms) => {
    let t;
    return (...a) => { clearTimeout(t); t = setTimeout(() => fn(...a), ms); };
  };
  const plural = (n, w) => `${n} ${w}${n === 1 ? "" : "s"}`;
  const fnId = (name) => "f:" + name;
  const extId = (pkg, name) => "x:" + pkg + "::" + name;
  const depId = (pkg) => "p:" + pkg;
  const fileId = (name) => "file:" + name;

  const shiny = () => window.HTMLWidgets && HTMLWidgets.shinyMode && window.Shiny;

  // Shiny proxy messages are routed to widget instances by element id
  const registry = {};
  const pending = {};
  if (window.HTMLWidgets && HTMLWidgets.shinyMode && window.Shiny &&
      !window.__funtangleHandler) {
    window.__funtangleHandler = true;
    Shiny.addCustomMessageHandler("funtangle-message", (msg) => {
      const inst = registry[msg.id];
      if (inst) inst.receive(msg);
      else (pending[msg.id] = pending[msg.id] || []).push(msg);
    });
  }

  const LAYOUTS = {
    auto: null,
    fcose: { name: "fcose", quality: "default", animate: false, randomize: true, padding: 24,
             nodeSeparation: 60, idealEdgeLength: 55, nodeRepulsion: 6500, packComponents: true },
    dagre: { name: "dagre", rankDir: "LR", nodeSep: 6, rankSep: 40, edgeSep: 4, padding: 24, spacingFactor: 1 },
    cose: { name: "cose", animate: false, nodeRepulsion: 9000, idealEdgeLength: 70,
            nodeOverlap: 12, componentSpacing: 60, padding: 24, randomize: true },
    breadthfirst: { name: "breadthfirst", directed: true, spacingFactor: 1.1, padding: 24 },
    concentric: { name: "concentric", minNodeSpacing: 12, padding: 24,
                  concentric: (n) => n.degree(), levelWidth: () => 2 },
    grid: { name: "grid", padding: 24, avoidOverlap: true }
  };

  const STYLE = [
    { selector: "node", style: {
      "label": "data(label)", "font-family": "ui-monospace, SFMono-Regular, Menlo, Consolas, monospace",
      "font-size": 12, "text-valign": "center", "text-halign": "center",
      "shape": "round-rectangle", "border-width": 1.5, "transition-property": "opacity", "transition-duration": "120ms"
    } },
    { selector: "node.fn, node.ext, node.file, node.pkg", style: { "width": "data(w)", "height": "data(h)" } },
    { selector: "node.proxy", style: { "width": "data(w)", "height": "data(h)", "opacity": 0 } },
    { selector: "node.fn", style: {
      "background-color": "#ffffff", "border-color": "#3b6fd4", "color": "#1d3b78"
    } },
    { selector: "node.fn.exported", style: {
      "background-color": "#3b6fd4", "border-color": "#2a55a8", "color": "#ffffff"
    } },
    // methods: dashed; generics: thick; S4: cut corners; R6: barrel
    { selector: "node.fn.s3_method, node.fn.s4_method", style: { "border-style": "dashed" } },
    { selector: "node.fn.s3_generic, node.fn.s4_generic", style: { "border-width": 3 } },
    { selector: "node.fn.s4_generic, node.fn.s4_method", style: { "shape": "cut-rectangle" } },
    { selector: "node.fn.r6_method", style: { "shape": "barrel" } },
    { selector: "node.fn.recursive", style: { "border-style": "double", "border-width": 4 } },
    // "Colour by" overlays replace the exported/internal colours
    { selector: "node.fn.cb", style: {
      "background-color": "data(cb)", "color": "data(cbText)", "border-color": "data(cbBorder)"
    } },
    { selector: "node.fn.cb.exported", style: { "border-width": 2.5 } },
    { selector: "node.ext", style: {
      "background-color": "#dcdcdc", "border-color": "#c2c2c2", "color": "#555555",
      "font-size": 11
    } },
    { selector: "node.dep", style: {
      "shape": "round-rectangle", "background-color": "#efefef", "background-opacity": 1,
      "border-color": "#c9c9c9", "border-style": "dashed", "border-width": 1.5,
      "label": "data(label)", "text-valign": "top", "text-halign": "center",
      "text-margin-y": 17, "color": "#8a8a8a", "font-size": 11, "font-weight": "bold",
      "padding": 18, "min-width": 60, "font-family": "system-ui, -apple-system, Segoe UI, sans-serif"
    } },
    // file view: files as boxes, dependency packages as grey boxes
    { selector: "node.file", style: {
      "background-color": "#eef3fc", "border-color": "#3b6fd4", "color": "#1d3b78", "border-width": 2
    } },
    { selector: "node.pkg", style: {
      "background-color": "#dcdcdc", "border-color": "#c2c2c2", "color": "#555555", "font-size": 11
    } },
    { selector: "edge", style: {
      "curve-style": "bezier", "width": 1.2, "line-color": "#a3b3d3",
      "target-arrow-shape": "triangle", "target-arrow-color": "#a3b3d3", "arrow-scale": 0.8,
      "transition-property": "opacity", "transition-duration": "120ms"
    } },
    { selector: "edge.ext", style: {
      "line-style": "dashed", "line-color": "#c8c8c8", "target-arrow-color": "#c8c8c8"
    } },
    { selector: "edge.dispatch", style: {
      "line-style": "dotted", "width": 1.8, "line-color": "#1f9e89", "target-arrow-color": "#1f9e89",
      "target-arrow-shape": "triangle-tee"
    } },
    { selector: "edge.fw", style: { "width": "data(width)" } },
    { selector: ".faded", style: { "opacity": 0.12 } },
    { selector: "node.dep.faded", style: { "opacity": 0.35 } },
    { selector: "edge.out", style: {
      "line-color": "#e8743b", "target-arrow-color": "#e8743b", "width": 2.2, "z-index": 10
    } },
    { selector: "edge.in", style: {
      "line-color": "#7a52c7", "target-arrow-color": "#7a52c7", "width": 2.2, "z-index": 10
    } },
    { selector: "node.focus", style: { "border-color": "#e8743b", "border-width": 3.5 } },
    { selector: "node.match", style: { "border-color": "#e8743b", "border-width": 3 } }
  ];

  const kindOf = (f) => f.kind || (f.s3 ? "s3_method" : "function");
  const KIND_LABEL = {
    function: "function", s3_generic: "S3 generic", s3_method: "S3 method",
    s4_generic: "S4 generic", s4_method: "S4 method", r6_method: "R6 method"
  };
  const KIND_PLURAL = {
    function: "functions", s3_generic: "S3 generics", s3_method: "S3 methods",
    s4_generic: "S4 generics", s4_method: "S4 methods", r6_method: "R6 methods"
  };
  const isNA = (v) => v == null || v === "NA" || (typeof v === "number" && isNaN(v));

  // "Colour by" schemes: each maps a function to one of its bins
  // [label, background, text]. `has` says whether the data supports it.
  const NA_BIN = ["no data", "#e6e6e6", "#666666"];
  const COLOUR_BY = {
    type: { label: "type" },
    complexity: {
      label: "complexity", title: "Cyclomatic complexity (decision points + 1)",
      bins: [["1–2", "#f7f7f7", "#333333"], ["3–5", "#fddbc7", "#333333"],
             ["6–10", "#f4a582", "#222222"], ["11–20", "#d6604d", "#ffffff"],
             ["> 20", "#b2182b", "#ffffff"]],
      bin: (f) => { const c = f.complexity; return isNA(c) ? null : c <= 2 ? 0 : c <= 5 ? 1 : c <= 10 ? 2 : c <= 20 ? 3 : 4; },
      has: (fns) => fns.some((f) => !isNA(f.complexity))
    },
    tests: {
      label: "tests", title: "Whether the package's tests use the function",
      bins: [["called by tests", "#1a9850", "#ffffff"], ["reached via calls", "#a6d96a", "#1d3b10"],
             ["not reached", "#fdae61", "#3a2200"]],
      bin: (f) => ({ direct: 0, indirect: 1, none: 2 })[f.tested] ?? null,
      has: (fns) => fns.some((f) => !isNA(f.tested))
    },
    unused: {
      label: "unused", title: "Functions nothing exported, registered or hooked can reach",
      bins: [["used", "#e8eefb", "#1d3b78"], ["unused", "#f46d43", "#ffffff"]],
      bin: (f) => (f.unused === true ? 1 : f.unused === false ? 0 : null),
      has: (fns) => fns.some((f) => typeof f.unused === "boolean")
    },
    coverage: {
      label: "coverage", title: "Share of the function's expressions run by the tests (covr)",
      bins: [["0%", "#d73027", "#ffffff"], ["1–49%", "#fc8d59", "#222222"],
             ["50–79%", "#fee08b", "#333333"], ["80–99%", "#91cf60", "#1d3b10"],
             ["100%", "#1a9850", "#ffffff"]],
      bin: (f) => { const c = f.coverage; return isNA(c) ? null : c <= 0 ? 0 : c < 50 ? 1 : c < 80 ? 2 : c < 100 ? 3 : 4; },
      has: (fns) => fns.some((f) => !isNA(f.coverage))
    }
  };

  HTMLWidgets.widget({
    name: "funtangle",
    type: "output",

    factory: function (el, width, height) {
      const state = {
        cache: {}, choices: [], embedded: new Set(), current: null, cy: null,
        layout: "auto", scrollZoom: false, showDeps: true, hideIsolated: false, focus: null,
        scope: null, loading: null, colourBy: "type", view: "functions"
      };

      // ---- DOM ---------------------------------------------------------------
      el.innerHTML = "";
      const root = h("div", "ft-root");
      const bar = h("div", "ft-toolbar");
      const combo = h("div", "ft-combo");
      const search = h("input", "ft-search");
      search.type = "search";
      search.placeholder = "Search packages…";
      search.setAttribute("aria-label", "Search packages");
      search.autocomplete = "off";
      const list = h("ul", "ft-options");
      list.setAttribute("role", "listbox");
      combo.append(search, list);

      const filter = h("input", "ft-filter");
      filter.type = "search";
      filter.placeholder = "Find function…";
      filter.setAttribute("aria-label", "Find function");

      const layoutSel = h("select", "ft-layout");
      layoutSel.setAttribute("aria-label", "Layout");
      Object.keys(LAYOUTS).forEach((k) => layoutSel.append(new Option(k, k)));

      const colourSel = h("select", "ft-colour");
      colourSel.setAttribute("aria-label", "Colour functions by");
      colourSel.title = "Colour functions by";
      Object.keys(COLOUR_BY).forEach((k) => colourSel.append(new Option("Colour: " + COLOUR_BY[k].label, k)));

      const viewSel = h("select", "ft-view");
      viewSel.setAttribute("aria-label", "View");
      viewSel.title = "Show functions, or the files they live in";
      viewSel.append(new Option("View: functions", "functions"), new Option("View: files", "files"));

      const depsLbl = h("label", "ft-toggle", '<input type="checkbox" checked> Dependencies');
      const depsBox = depsLbl.querySelector("input");
      const isoLbl = h("label", "ft-toggle", '<input type="checkbox"> Hide unconnected');
      const isoBox = isoLbl.querySelector("input");
      const panelBtn = h("button", "ft-btn", "Details");
      panelBtn.type = "button";
      panelBtn.title = "Show or hide the details panel";

      const scopeChip = h("button", "ft-scope");
      scopeChip.type = "button";
      scopeChip.title = "Show the whole package again";
      scopeChip.addEventListener("click", () => setScope(null));

      bar.append(combo, viewSel, filter, layoutSel, colourSel, depsLbl, isoLbl, scopeChip, h("span", "ft-spacer"), panelBtn);

      const body = h("div", "ft-body");
      const graph = h("div", "ft-graph");
      const panel = h("div", "ft-panel");
      const overlay = h("div", "ft-overlay");
      const tip = h("div", "ft-tip");
      const legend = h("div", "ft-legend");
      const zoomBox = h("div", "ft-zoom");
      const zIn = h("button", "", "+"), zOut = h("button", "", "\u2212"), zFit = h("button", "", "\u2922");
      [[zIn, "Zoom in"], [zOut, "Zoom out"], [zFit, "Fit whole graph"]].forEach(([b, t]) => {
        b.type = "button"; b.title = t; b.setAttribute("aria-label", t);
      });
      zoomBox.append(zIn, zOut, zFit);
      const hint = h("div", "ft-hint-toast");
      graph.append(overlay, tip, legend, zoomBox, hint);
      body.append(graph, panel);
      root.append(bar, body);
      el.append(root);

      // ---- package switching -------------------------------------------------
      function setOverlay(html) {
        overlay.innerHTML = html || "";
        overlay.style.display = html ? "flex" : "none";
      }

      function showPackage(name) {
        if (!name) return;
        search.value = name;
        closeList();
        if (state.cache[name]) {
          if (state.current !== name) state.scope = null;
          state.current = name;
          state.loading = null;
          setOverlay(null);
          // open on the requested function the first time only
          const f0 = state.initialFocus;
          state.initialFocus = null;
          draw(f0 || undefined);
          if (shiny()) Shiny.setInputValue(el.id + "_package", name);
          return;
        }
        if (shiny()) {
          state.loading = name;
          setOverlay(`<div class="ft-spinner"></div><div>Analysing <b>${esc(name)}</b>…</div>`);
          Shiny.setInputValue(el.id + "_request", { package: name, nonce: Date.now() },
                              { priority: "event" });
        } else {
          setOverlay(`<div><b>${esc(name)}</b> is not embedded in this page.</div>` +
            `<div class="ft-muted">Static pages can only show packages passed to ` +
            `<code>funtangle()</code>. Use Shiny to load packages on demand.</div>`);
        }
      }

      function receive(msg) {
        // filed under what was asked for, which may be a spec ("r-lib/cli")
        const key = msg.request || msg.package;
        if (msg.type === "data") {
          state.cache[key] = msg.data;
          state.embedded.add(key);
          if (!state.choices.includes(key)) state.choices.push(key);
          if (state.loading === key || !state.current) showPackage(key);
        } else if (msg.type === "error") {
          if (state.loading === key) {
            state.loading = null;
            setOverlay(`<div>Could not analyse <b>${esc(key)}</b></div>` +
                       `<div class="ft-muted">${esc(msg.message)}</div>`);
          }
        }
      }

      // ---- combobox ----------------------------------------------------------
      let active = -1;
      let shown = [];
      function matches(q) {
        q = q.trim().toLowerCase();
        const pre = [], sub = [];
        const src = state.choices;
        for (let i = 0; i < src.length && pre.length < 80; i++) {
          const n = src[i], l = n.toLowerCase();
          if (!q || l.startsWith(q)) pre.push(n);
          else if (sub.length < 80 && l.includes(q)) sub.push(n);
        }
        // exact match first, then loaded packages, then the rest
        const out = pre.concat(sub).slice(0, 80);
        out.sort((a, b) =>
          (b.toLowerCase() === q) - (a.toLowerCase() === q) ||
          state.embedded.has(b) - state.embedded.has(a));
        return out;
      }
      // in Shiny anything typed can be requested: a name not in the list, or a
      // spec such as owner/repo, pkg@1.0.0, bioc::pkg or universe::owner/pkg
      const SPEC_RE = /^[A-Za-z0-9._:/@-]+$/;
      function requestable(q) {
        q = q.trim();
        return shiny() && q && SPEC_RE.test(q) && !state.choices.includes(q) ? q : null;
      }
      function renderList() {
        const q = search.value === state.current ? "" : search.value;
        shown = matches(q);
        list.innerHTML = "";
        const req = requestable(q);
        if (req) {
          const li = h("li", "ft-spec", `Analyse <code>${esc(req)}</code>`);
          li.setAttribute("role", "option");
          li.title = "Fetch and analyse this package or spec";
          li.addEventListener("mousedown", (e) => { e.preventDefault(); showPackage(req); });
          list.append(li);
        } else if (!shown.length) {
          list.append(h("li", "ft-empty", "No matching packages"));
        }
        shown.forEach((n, i) => {
          const li = h("li", i === active ? "ft-active" : "", esc(n));
          li.setAttribute("role", "option");
          if (state.embedded.has(n)) li.append(h("span", "ft-badge", "loaded"));
          li.addEventListener("mousedown", (e) => { e.preventDefault(); showPackage(n); });
          list.append(li);
        });
        list.style.display = "block";
      }
      function closeList() { list.style.display = "none"; active = -1; }
      search.addEventListener("focus", () => { search.select(); active = -1; renderList(); });
      search.addEventListener("input", () => { active = -1; renderList(); });
      search.addEventListener("blur", () => setTimeout(() => {
        closeList();
        if (state.current && !search.value) search.value = state.current;
      }, 100));
      search.addEventListener("keydown", (e) => {
        if (e.key === "ArrowDown" || e.key === "ArrowUp") {
          e.preventDefault();
          if (list.style.display !== "block") renderList();
          active = Math.max(0, Math.min(shown.length - 1, active + (e.key === "ArrowDown" ? 1 : -1)));
          renderList();
          const a = list.querySelector(".ft-active");
          if (a) a.scrollIntoView({ block: "nearest" });
        } else if (e.key === "Enter") {
          e.preventDefault();
          if (active < 0) shown = matches(search.value); // value may not have fired "input"
          const typed = search.value.trim();
          const pick = active >= 0 ? shown[active]
            : (/[/@:]/.test(typed) && requestable(typed)) || shown[0] ||
              (state.choices.includes(typed) ? typed : requestable(typed));
          if (pick) { showPackage(pick); search.blur(); }
        } else if (e.key === "Escape") {
          closeList();
          search.value = state.current || "";
          search.blur();
        }
      });

      // ---- graph ---------------------------------------------------------------
      function nodeSize(label, loc, ext) {
        const w = Math.max(30, label.length * (ext ? 6.8 : 7.4) + 18);
        const hgt = ext ? 22 : 24 + Math.min(26, Math.sqrt(Math.max(0, loc || 0)) * 1.7);
        return { w, h: hgt };
      }

      // which views this package's data supports
      const hasFunctions = (data) => vals(data.functions).length > 0;
      const hasFiles = (data) => !!(data.files && arr(data.files.nodes).length);
      function currentView(data) {
        if (state.view === "files" && hasFiles(data)) return "files";
        return hasFunctions(data) || !hasFiles(data) ? "functions" : "files";
      }

      function fileSize(label, loc, pkg) {
        const w = Math.max(40, label.length * 7.6 + 24);
        const hgt = pkg ? 24 : 30 + Math.min(40, Math.sqrt(Math.max(0, loc || 0)) * 1.4);
        return { w, h: hgt };
      }

      function buildFileElements(data) {
        const nodes = [], edges = [];
        const have = new Set();
        arr(data.files.nodes).forEach((n) => {
          if (!n.internal && !state.showDeps) return;
          const id = n.internal ? fileId(n.name) : depId(n.name);
          have.add(id);
          nodes.push({ group: "nodes", classes: n.internal ? "file" : "pkg",
                       data: Object.assign({ id, label: n.name, kind: n.internal ? "file" : "pkg",
                                             name: n.name, pkg: n.name },
                                           fileSize(n.name, n.loc, !n.internal)) });
        });
        const byId = {};
        arr(data.files.nodes).forEach((n) => { byId[n.name] = n; });
        arr(data.files.edges).forEach((e) => {
          const src = fileId(e.from);
          const tgt = (byId[e.to] && byId[e.to].internal) ? fileId(e.to) : depId(e.to);
          if (!have.has(src) || !have.has(tgt)) return;
          const cls = e.type === "dispatch" ? "dispatch" : e.type === "external" ? "ext" : "int";
          edges.push({ group: "edges", classes: cls + " fw",
                       data: { id: "fe:" + e.from + "->" + e.to + ":" + e.type, source: src, target: tgt,
                               type: e.type, weight: e.weight, pairs: e.n_pairs,
                               width: Math.min(8, 1.2 + Math.log2(Math.max(1, e.weight || 1)) * 1.3) } });
        });
        return nodes.concat(edges);
      }

      function buildElements(data) {
        if (currentView(data) === "files") return finishElements(buildFileElements(data));
        const fns = vals(data.functions);
        const nodes = [], edges = [];
        const have = new Set(fns.map((f) => f.name));
        fns.forEach((f) => {
          const rec = arr(f.calls).includes(f.name);
          const cls = ["fn", f.exported ? "exported" : "internal", kindOf(f),
                       rec ? "recursive" : "", f.unused === true ? "unused" : ""].join(" ");
          nodes.push({ group: "nodes", classes: cls,
                       data: Object.assign({ id: fnId(f.name), label: f.name, kind: "fn", name: f.name },
                                           nodeSize(f.name, f.loc, false)) });
          arr(f.calls).forEach((c) => {
            if (!have.has(c) || c === f.name) return; // recursion: shown as a double border
            edges.push({ group: "edges", classes: "int",
                         data: { id: "e:" + f.name + "->" + c, source: fnId(f.name), target: fnId(c) } });
          });
          // a generic dispatches to its methods
          arr(f.dispatches).forEach((m) => {
            if (!have.has(m) || m === f.name) return;
            edges.push({ group: "edges", classes: "dispatch",
                         data: { id: "d:" + f.name + "->" + m, source: fnId(f.name), target: fnId(m) } });
          });
        });
        if (state.showDeps) {
          arr(data.deps).forEach((d) => {
            nodes.push({ group: "nodes", classes: "dep",
                         data: { id: depId(d.package), label: d.package, kind: "dep", pkg: d.package } });
            arr(d.functions).forEach((g) => {
              const id = extId(d.package, g.name);
              nodes.push({ group: "nodes", classes: "ext",
                           data: Object.assign({ id, label: g.name, kind: "ext", pkg: d.package,
                                                 name: g.name, parent: depId(d.package) },
                                               nodeSize(g.name, 0, true)) });
              arr(g.callers).forEach((c) => {
                if (!have.has(c)) return;
                edges.push({ group: "edges", classes: "ext",
                             data: { id: "x:" + c + "->" + id, source: fnId(c), target: id } });
              });
            });
          });
        }
        return finishElements(nodes.concat(edges));
      }

      // neighbourhood scope and "hide unconnected", for either view
      function finishElements(all) {
        const nodes = [], edges = [];
        if (state.scope) all = neighbourhood(all, state.scope, 2);
        if (state.hideIsolated) {
          const deg = {};
          nodes.length = 0; edges.length = 0;
          all.forEach((e) => (e.group === "nodes" ? nodes : edges).push(e));
          edges.forEach((e) => {
            if (e.data.source === e.data.target) return;
            deg[e.data.source] = 1; deg[e.data.target] = 1;
          });
          const keep = nodes.filter((n) => n.data.kind === "dep" || deg[n.data.id]);
          const parents = new Set(keep.filter((n) => n.data.parent).map((n) => n.data.parent));
          const kept = keep.filter((n) => n.data.kind !== "dep" || parents.has(n.data.id));
          const ids = new Set(kept.map((n) => n.data.id));
          return kept.concat(edges.filter((e) => ids.has(e.data.source) && ids.has(e.data.target)));
        }
        return all;
      }

      function colourScheme() {
        const fns = vals((state.cache[state.current] || {}).functions);
        const s = COLOUR_BY[state.colourBy];
        return s && s.bins && s.has(fns) ? s : null;
      }

      // colour function nodes by the chosen measure (no relayout needed)
      function applyColours() {
        const cy = state.cy, data = state.cache[state.current];
        if (!cy || !data) return;
        const s = colourScheme();
        cy.batch(() => cy.nodes(".fn").forEach((n) => {
          if (!s) { n.removeClass("cb"); return; }
          const f = data.functions[n.data("name")] || {};
          const i = s.bin(f);
          const [, bg, fg] = i == null ? NA_BIN : s.bins[i];
          n.data({ cb: bg, cbText: fg, cbBorder: f.exported ? "#1d3b78" : "#8c96ad" });
          n.addClass("cb");
        }));
        renderLegend();
      }

      // grey out measures this package has no data for (coverage needs covr
      // results; tests need a tests/ folder)
      function syncColourSel() {
        const fns = vals((state.cache[state.current] || {}).functions);
        Array.from(colourSel.options).forEach((o) => {
          const sch = COLOUR_BY[o.value];
          o.disabled = !!sch.bins && !sch.has(fns);
          o.title = o.disabled ? `No ${sch.label} data for this package` : (sch.title || "");
        });
        colourSel.value = colourScheme() ? state.colourBy : "type";
        const data = state.cache[state.current] || {};
        const files = currentView(data) === "files";
        colourSel.disabled = files;
        viewSel.value = currentView(data);
        viewSel.options[0].disabled = !hasFunctions(data);
        viewSel.options[1].disabled = !hasFiles(data);
        viewSel.options[1].title = hasFiles(data) ? "" : "No file names: analyse the source (prefer_source = TRUE)";
        filter.placeholder = files ? "Find file…" : "Find function…";
      }

      function renderLegend() {
        const data = state.cache[state.current];
        if (!data) { legend.innerHTML = ""; return; }
        const fns = vals(data.functions);
        const s = colourScheme();
        const sw = (style, label, cls) =>
          `<span><i class="ft-sw ${cls || ""}" style="${style}"></i>${esc(label)}</span>`;
        let html = "";
        if (currentView(data) === "files") {
          const types = new Set(arr(data.files.edges).map((e) => e.type));
          html += sw("background:#eef3fc;border-color:#3b6fd4", "file") +
                  (state.showDeps && arr(data.files.nodes).some((n) => !n.internal) ? sw("", "dependency", "ft-sw-ext") : "") +
                  (types.has("dispatch") ? `<span><i class="ft-ln-disp"></i>dispatch</span>` : "") +
                  `<span class="ft-legend-note">box height ∝ lines of code · line width ∝ call sites</span>`;
          legend.innerHTML = html;
          return;
        }
        if (s) {
          html += `<span class="ft-legend-title" title="${esc(s.title)}">${esc(s.label)}:</span>`;
          html += s.bins.map(([l, bg]) => sw(`background:${bg};border-color:#8c96ad`, l)).join("");
          if (fns.some((f) => s.bin(f) == null)) html += sw(`background:${NA_BIN[1]};border-color:#bbb`, NA_BIN[0]);
          html += `<span class="ft-legend-note">thick border = exported</span>`;
        } else {
          html += sw("", "exported", "ft-sw-exp") + sw("", "internal", "ft-sw-int") +
                  (state.showDeps && arr(data.deps).length ? sw("", "dependency", "ft-sw-ext") : "");
          const kinds = new Set(fns.map(kindOf));
          if (kinds.has("s3_generic") || kinds.has("s4_generic")) html += sw("", "generic", "ft-sw-gen");
          if (kinds.has("s3_method") || kinds.has("s4_method")) html += sw("", "method", "ft-sw-s3");
          if (kinds.has("s4_generic") || kinds.has("s4_method")) html += sw("", "S4", "ft-sw-s4");
          if (kinds.has("r6_method")) html += sw("", "R6", "ft-sw-r6");
          if (fns.some((f) => arr(f.dispatches).length)) html += `<span><i class="ft-ln-disp"></i>dispatch</span>`;
          if (fns.some((f) => arr(f.calls).includes(f.name))) html += sw("", "recursive", "ft-sw-rec");
          html += `<span class="ft-legend-note">box height ∝ lines of code</span>`;
        }
        legend.innerHTML = html;
      }

      // callers and callees of `id`, up to `depth` steps either way
      function neighbourhood(all, id, depth) {
        const out = {}, inn = {};
        all.forEach((e) => {
          if (e.group !== "edges") return;
          (out[e.data.source] = out[e.data.source] || []).push(e.data.target);
          (inn[e.data.target] = inn[e.data.target] || []).push(e.data.source);
        });
        const keep = new Set([id]);
        [out, inn].forEach((adj) => {
          let frontier = [id];
          for (let d = 0; d < depth; d++) {
            const next = [];
            frontier.forEach((n) => (adj[n] || []).forEach((m) => {
              if (!keep.has(m)) { keep.add(m); next.push(m); }
            }));
            frontier = next;
          }
        });
        const parents = new Set();
        all.forEach((e) => { if (e.group === "nodes" && keep.has(e.data.id) && e.data.parent) parents.add(e.data.parent); });
        return all.filter((e) => e.group === "nodes"
          ? keep.has(e.data.id) || parents.has(e.data.id)
          : keep.has(e.data.source) && keep.has(e.data.target));
      }

      function setScope(id) {
        state.scope = id;
        const focus = id;
        draw(focus);
      }

      function layoutName() {
        if (state.layout !== "auto") return state.layout;
        const n = state.cy ? state.cy.nodes().length : 0;
        return n > BIG ? "fcose" : "dagre";
      }

      // dagre puts every function of a dependency in the same rank, i.e. one
      // long column (LR) or row (TB), and lines everything else up against it.
      // So big dependency boxes are swapped for a placeholder the size of a
      // packed grid while dagre runs, and their functions are then laid out
      // in that grid, ordered by where their callers are.
      function dagreOnce(dir) {
        const cy = state.cy;
        const lr = dir === "LR";
        const big = cy.nodes(".dep").filter((p) => p.children().length > 8);
        const grids = [], proxyEls = [];
        big.forEach((p) => {
          const kids = p.children();
          const n = kids.length;
          const cw = Math.max(...kids.map((k) => k.width())) + 10;
          const ch = Math.max(...kids.map((k) => k.height())) + 8;
          // LR: grid about 1.5x taller than wide; TB: about 1.5x wider than tall
          const cols = lr ? Math.max(1, Math.round(Math.sqrt((n * ch) / (1.5 * cw))))
                          : Math.ceil(n / Math.max(1, Math.round(Math.sqrt((n * cw) / (1.5 * ch)))));
          const rows = Math.ceil(n / cols);
          const id = "proxy:" + p.id();
          grids.push({ p, kids, cw, ch, cols, rows, id });
          proxyEls.push({ group: "nodes", classes: "proxy", data: { id, label: "", w: cols * cw, h: rows * ch } });
          kids.incomers("node").forEach((c) => {
            if (c.isChild() && c.parent().same(p)) return;
            proxyEls.push({ group: "edges", classes: "proxy",
                            data: { id: id + "<" + c.id(), source: c.id(), target: id } });
          });
        });
        const added = cy.add(proxyEls);
        const hidden = big.union(big.children()).union(big.children().connectedEdges());
        cy.elements().not(hidden).layout(Object.assign({}, LAYOUTS.dagre,
          { rankDir: dir, fit: false, animate: false })).run();
        grids.forEach((g) => {
          const c = cy.getElementById(g.id).position();
          const key = lr ? "y" : "x";
          const callerPos = (k) => {
            const inc = k.incomers("node");
            return inc.length ? inc.reduce((s, m) => s + m.position(key), 0) / inc.length : 0;
          };
          const order = g.kids.toArray().map((k) => [k, callerPos(k)]).sort((a, b) => a[1] - b[1]);
          order.forEach(([k], i) => {
            // LR: fill column by column (top to bottom); TB: row by row
            const col = lr ? Math.floor(i / g.rows) : i % g.cols;
            const row = lr ? i % g.rows : Math.floor(i / g.cols);
            k.position({ x: c.x - (g.cols * g.cw) / 2 + g.cw / 2 + col * g.cw,
                         y: c.y - (g.rows * g.ch) / 2 + g.ch / 2 + row * g.ch });
          });
        });
        cy.remove(added);
      }

      // run dagre left-to-right and top-to-bottom; keep whichever fits the
      // view better, preferring left-to-right unless top-to-bottom is clearly
      // better
      function runDagre() {
        const cy = state.cy;
        const W = graph.clientWidth || 600, H = graph.clientHeight || 400;
        const leaves = cy.nodes().filter((n) => !n.isParent());
        let best = null;
        ["LR", "TB"].forEach((dir) => {
          dagreOnce(dir);
          const bb = cy.elements().boundingBox();
          const zoom = Math.min(W / Math.max(bb.w, 1), H / Math.max(bb.h, 1));
          if (!best || zoom > best.zoom * 1.25) {
            const pos = {};
            leaves.forEach((n) => { pos[n.id()] = Object.assign({}, n.position()); });
            best = { zoom, pos };
          }
        });
        leaves.positions((n) => best.pos[n.id()]);
        cy.fit(undefined, 24);
      }

      // fit the graph if it stays readable; otherwise zoom to a readable level
      // around the most connected function and let the user pan or press Fit
      function readableView() {
        const cy = state.cy;
        cy.fit(undefined, 24);
        if (cy.zoom() >= READABLE) {
          if (cy.zoom() > 1.6) { cy.zoom(1.6); cy.center(); }
          return;
        }
        const fns = cy.nodes(".fn");
        const hub = fns.length ? fns.max((n) => n.degree()).ele : cy.nodes()[0];
        cy.zoom(READABLE);
        cy.center(hub);
        flash("Zoomed in to keep labels readable. Press \u2922 to see the whole graph.");
      }

      let hintTimer;
      function flash(msg) {
        hint.textContent = msg;
        hint.classList.add("ft-show");
        clearTimeout(hintTimer);
        hintTimer = setTimeout(() => hint.classList.remove("ft-show"), 3200);
      }

      function zoomBy(f) {
        const cy = state.cy;
        if (!cy) return;
        cy.animate({ zoom: { level: cy.zoom() * f,
                             renderedPosition: { x: graph.clientWidth / 2, y: graph.clientHeight / 2 } } },
                   { duration: 150 });
      }
      zIn.addEventListener("click", () => zoomBy(1.3));
      zOut.addEventListener("click", () => zoomBy(1 / 1.3));
      zFit.addEventListener("click", () => state.cy && state.cy.fit(undefined, 24));

      // Inside a document the mouse wheel should scroll the page, not zoom the
      // graph; zoom with Ctrl/Cmd + wheel (or a trackpad pinch) instead.
      graph.addEventListener("wheel", (e) => {
        if (state.scrollZoom || e.ctrlKey || e.metaKey) return;
        e.stopPropagation(); // keep it from cytoscape; the page scrolls
        flash("Use Ctrl + scroll (\u2318 + scroll on a Mac) or pinch to zoom.");
      }, { capture: true });

      function runLayout(done) {
        if (!state.cy) return;
        const name = layoutName();
        const go = () => {
          const opts = Object.assign({ fit: true, animate: false }, LAYOUTS[name]);
          try {
            if (name === "dagre") runDagre();
            else state.cy.layout(opts).run();
          } catch (err) {
            console.warn("funtangle: layout failed, falling back to grid", err);
            state.cy.layout({ name: "grid", fit: true }).run();
          }
          readableView();
          if (!state.loading) setOverlay(null);
          if (done) done();
        };
        if (state.cy.nodes().length > BIG) {
          // let the browser paint the notice before the (blocking) layout runs
          setOverlay(`<div class="ft-spinner"></div><div>Laying out ${state.cy.nodes().length} functions…</div>`);
          setTimeout(go, 30);
        } else go();
      }

      function draw(focusId) {
        const data = state.cache[state.current];
        if (!data) return;
        if (state.cy) { state.cy.destroy(); state.cy = null; }
        state.focus = null;
        filter.value = "";
        scopeChip.style.display = state.scope ? "inline-flex" : "none";
        if (state.scope) {
          scopeChip.innerHTML = `Neighbourhood of <code>${esc(state.scope.replace(/^[fx]:/, ""))}</code> <span aria-hidden="true">✕</span>`;
        }
        const elements = buildElements(data);
        state.cy = cytoscape({
          container: graph, elements, style: STYLE,
          minZoom: 0.05, maxZoom: 4, boxSelectionEnabled: false, autoungrabify: false
        });
        // cytoscape appends its own canvas container; keep overlays on top
        graph.append(overlay, tip, legend, zoomBox, hint);
        bindEvents();
        syncColourSel();
        applyColours();
        renderOverview();
        runLayout(() => { if (focusId) select(focusId, state.cy.nodes().length > 60); });
      }

      function bindEvents() {
        const cy = state.cy;
        cy.on("tap", "node", (e) => select(e.target.id()));
        cy.on("tap", (e) => { if (e.target === cy) select(null); });
        cy.on("dbltap", "node.fn, node.file", (e) => setScope(e.target.id()));
        cy.on("mouseover", "node", (e) => showTip(e.target));
        cy.on("mouseout", "node", () => { tip.style.display = "none"; });
        cy.on("mouseover", "edge.fw", (e) => showEdgeTip(e.target, e.renderedPosition));
        cy.on("mouseout", "edge.fw", () => { tip.style.display = "none"; });
        cy.on("pan zoom", () => { tip.style.display = "none"; });
      }

      function showTip(node) {
        const d = node.data();
        const data = state.cache[state.current];
        let html;
        if (d.kind === "fn") {
          const f = data.functions[d.name] || {};
          const doc = f.topic && data.docs ? data.docs[f.topic] : null;
          const k = kindOf(f);
          html = `<b>${esc(d.name)}</b>` + (k !== "function" ? ` <span class="ft-muted">${KIND_LABEL[k]}</span>` : "") +
            (doc && doc.title ? `<div>${rich(doc.title)}</div>` : "") +
            `<div class="ft-muted">${plural(f.loc || 0, "line")}` +
            (isNA(f.complexity) ? "" : ` · complexity ${f.complexity}`) +
            ` · fan-in ${f.fan_in ?? arr(f.callers).length} · fan-out ${f.fan_out ?? arr(f.calls).length}</div>` +
            (f.unused === true ? `<div class="ft-warn-text">unused: nothing reaches it</div>` : "");
        } else if (d.kind === "ext") {
          html = `<b>${esc(d.pkg)}::${esc(d.name)}</b>`;
        } else if (d.kind === "file") {
          const n = fileNode(d.name) || {};
          html = `<b>R/${esc(d.name)}</b><div class="ft-muted">${plural(n.n_functions || 0, "function")} · ` +
            `${plural(n.loc || 0, "line")}` + (isNA(n.mean_complexity) ? "" : ` · mean complexity ${n.mean_complexity}`) + `</div>`;
        } else {
          html = `<b>${esc(d.pkg)}</b><div class="ft-muted">dependency</div>`;
        }
        tip.innerHTML = html;
        const p = node.renderedPosition();
        tip.style.display = "block";
        const gw = graph.clientWidth;
        tip.style.left = Math.min(gw - tip.offsetWidth - 8, Math.max(8, p.x + 12)) + "px";
        tip.style.top = Math.max(8, p.y - node.renderedOuterHeight() / 2 - tip.offsetHeight - 6) + "px";
      }

      function showEdgeTip(edge, pos) {
        const d = edge.data();
        const what = d.type === "dispatch" ? "dispatch link" : "call site";
        tip.innerHTML = `<b>${esc(edge.source().data("label"))} → ${esc(edge.target().data("label"))}</b>` +
          `<div class="ft-muted">${plural(d.weight || 0, what)}` +
          (d.type === "dispatch" ? "" : ` · ${plural(d.pairs || 0, "function pair")}`) + `</div>`;
        tip.style.display = "block";
        const gw = graph.clientWidth;
        tip.style.left = Math.min(gw - tip.offsetWidth - 8, Math.max(8, pos.x + 12)) + "px";
        tip.style.top = Math.max(8, pos.y - tip.offsetHeight - 10) + "px";
      }

      function fileNode(name) {
        const data = state.cache[state.current];
        return data && data.files ? arr(data.files.nodes).find((n) => n.name === name) : null;
      }

      function clearHighlight() {
        if (!state.cy) return;
        state.cy.elements().removeClass("faded out in focus match");
      }

      function select(id, center) {
        clearHighlight();
        const cy = state.cy;
        state.focus = id;
        if (!id || !cy) { renderOverview(); return; }
        const node = cy.getElementById(id);
        if (node.empty()) { renderOverview(); return; }
        const d = node.data();
        let keep;
        if (d.kind === "dep") {
          const kids = node.children();
          keep = kids.union(kids.incomers()).union(node);
        } else {
          const outE = node.outgoers("edge"), inE = node.incomers("edge");
          outE.addClass("out");
          inE.addClass("in");
          keep = node.union(outE).union(inE).union(outE.targets()).union(inE.sources());
          keep = keep.union(keep.nodes().parents());
        }
        node.addClass("focus");
        cy.elements().not(keep).addClass("faded");
        if (center) cy.animate({ center: { eles: node }, zoom: Math.max(cy.zoom(), 0.9) },
                               { duration: 250 });
        if (d.kind === "fn") renderFunction(d.name);
        else if (d.kind === "ext") renderExternal(d.pkg, d.name);
        else if (d.kind === "file") renderFile(d.name);
        else renderDep(d.pkg);
        if (shiny() && (d.kind === "fn" || d.kind === "ext")) {
          Shiny.setInputValue(el.id + "_function",
            { package: d.kind === "ext" ? d.pkg : state.current, name: d.name, external: d.kind === "ext" },
            { priority: "event" });
        }
      }

      // jump to a function (from the panel), even if hidden from the graph
      function goTo(id) {
        const cy = state.cy;
        if (cy && !cy.getElementById(id).empty()) return select(id, true);
        const data = state.cache[state.current];
        const want = id.startsWith("file:") ? "files" : id.startsWith("f:") ? "functions" : null;
        if (data && want && currentView(data) !== want &&
            (want === "files" ? hasFiles(data) : hasFunctions(data))) {
          return setView(want, id);
        }
        clearHighlight();
        state.focus = id;
        if (id.startsWith("f:")) renderFunction(id.slice(2));
        else if (id.startsWith("x:")) {
          const [pkg, name] = id.slice(2).split("::");
          renderExternal(pkg, name);
        } else if (id.startsWith("p:")) renderDep(id.slice(2));
        else if (id.startsWith("file:")) renderFile(id.slice(5));
      }

      function applyFilter() {
        const cy = state.cy;
        if (!cy) return;
        const q = filter.value.trim().toLowerCase();
        cy.elements().removeClass("match faded");
        if (!q) { if (state.focus) select(state.focus); return; }
        const hits = cy.nodes().filter((n) => n.data("kind") !== "dep" &&
                                         String(n.data("label")).toLowerCase().includes(q));
        cy.elements().not(hits.union(hits.parents())).addClass("faded");
        hits.addClass("match");
        return hits;
      }
      filter.addEventListener("input", debounce(applyFilter, 120));
      filter.addEventListener("keydown", (e) => {
        if (e.key !== "Enter") return;
        const hits = applyFilter();
        if (hits && hits.length) {
          const q = filter.value.trim().toLowerCase();
          const exact = hits.filter((n) => String(n.data("label")).toLowerCase() === q);
          select((exact.length ? exact[0] : hits[0]).id(), true);
        }
      });

      function setView(view, focusId) {
        state.view = view;
        state.scope = null;
        draw(focusId);
      }
      viewSel.addEventListener("change", () => setView(viewSel.value));
      layoutSel.addEventListener("change", () => { state.layout = layoutSel.value; runLayout(); });
      colourSel.addEventListener("change", () => { state.colourBy = colourSel.value; applyColours(); });
      root.addEventListener("keydown", (e) => {
        if (e.key === "Escape" && state.scope && e.target.tagName !== "INPUT") setScope(null);
      });
      depsBox.addEventListener("change", () => { state.showDeps = depsBox.checked; draw(); });
      isoBox.addEventListener("change", () => { state.hideIsolated = isoBox.checked; draw(); });
      panelBtn.addEventListener("click", () => {
        root.classList.toggle("ft-nopanel");
        if (state.cy) { state.cy.resize(); readableView(); }
      });

      // ---- details panel --------------------------------------------------------
      function fnLink(name, cls) {
        return `<a href="#" class="ft-link ${cls || ""}" data-go="${esc(fnId(name))}">${esc(name)}</a>`;
      }
      function extLink(full) {
        const i = full.indexOf("::");
        const pkg = full.slice(0, i), name = full.slice(i + 2);
        return `<a href="#" class="ft-link ft-link-ext" data-go="${esc(extId(pkg, name))}">` +
               `<span class="ft-muted">${esc(pkg)}::</span>${esc(name)}</a>`;
      }
      function linkList(items, render, empty) {
        if (!items.length) return `<div class="ft-muted">${empty}</div>`;
        return `<div class="ft-chips">${items.map(render).join("")}</div>`;
      }
      function paras(p) {
        return arr(p).map((x) => `<p>${rich(x)}</p>`).join("");
      }
      function setPanel(html) {
        panel.innerHTML = html;
        panel.scrollTop = 0;
        panel.querySelectorAll("[data-go]").forEach((a) =>
          a.addEventListener("click", (e) => { e.preventDefault(); goTo(a.getAttribute("data-go")); }));
        panel.querySelectorAll("[data-scope]").forEach((b) =>
          b.addEventListener("click", () => setScope(b.getAttribute("data-scope") || null)));
        panel.querySelectorAll("[data-overview]").forEach((a) =>
          a.addEventListener("click", (e) => { e.preventDefault(); select(null); }));
      }
      function stat(label, value) {
        return `<div class="ft-stat"><div class="ft-stat-v">${esc(value)}</div>` +
               `<div class="ft-stat-l">${esc(label)}</div></div>`;
      }

      function h4(text) {
        return `<div class="ft-h4" role="heading" aria-level="4">${text}</div>`;
      }
      function fnTable(items, value) {
        return `<table class="ft-table">${items.map((f) =>
          `<tr><td>${fnLink(f.name)}</td><td class="ft-num">${value(f)}</td></tr>`).join("")}</table>`;
      }

      function renderOverview() {
        const data = state.cache[state.current];
        if (!data) return;
        const p = data.package, fns = vals(data.functions), deps = arr(data.deps);
        const topLoc = fns.slice().sort((a, b) => b.loc - a.loc).slice(0, 8);
        const topCalled = fns.filter((f) => arr(f.callers).length)
          .sort((a, b) => arr(b.callers).length - arr(a.callers).length).slice(0, 8);
        const topComplex = fns.filter((f) => f.complexity > 1)
          .sort((a, b) => b.complexity - a.complexity).slice(0, 8);
        const unusedFns = fns.filter((f) => f.unused === true).map((f) => f.name).sort();
        const declared = [].concat(arr(p.depends), arr(p.imports));
        const unusedDeps = declared.filter((d) => !deps.some((x) => x.package === d));
        const kinds = p.kinds || {};
        const kindLine = Object.keys(kinds).filter((k) => k !== "function" && kinds[k] > 0)
          .map((k) => `${kinds[k]} ${kinds[k] === 1 ? KIND_LABEL[k] : KIND_PLURAL[k]}`);
        const tested = fns.filter((f) => !isNA(f.tested));
        const nDirect = tested.filter((f) => f.tested === "direct").length;
        const nIndirect = tested.filter((f) => f.tested === "indirect").length;
        let tests;
        if (!tested.length) {
          tests = `<div class="ft-muted">No tests found${p.source === "installed" ? " (installed packages often ship without them)" : ""}.</div>`;
        } else {
          tests = `<div class="ft-small">${plural(p.n_test_files || 0, "test file")}: ` +
            `${nDirect} functions called directly, ${nIndirect} reached through them, ` +
            `${tested.length - nDirect - nIndirect} not reached.</div>` +
            (isNA(p.coverage) ? `<div class="ft-muted ft-small">Pass <code>coverage = covr::package_coverage()</code> for line coverage.</div>`
              : `<div class="ft-small">Line coverage: <b>${esc(p.coverage)}%</b></div>`);
        }
        setPanel(
          `<div class="ft-kicker">Package · ${esc(p.source_detail || p.source)}</div>` +
          `<div class="ft-h3" role="heading" aria-level="3">${esc(p.name)} <span class="ft-ver">${esc(p.version || "")}</span></div>` +
          (p.title ? `<div class="ft-title">${rich(p.title)}</div>` : "") +
          `<div class="ft-stats">${stat("functions", p.n_functions)}${stat("exported", p.n_exported)}` +
          `${stat("lines of code", p.total_loc)}${stat(fns.length ? "internal calls" : "calls between files", p.n_edges)}` +
          (isNA(p.mean_complexity) ? "" : stat("mean complexity", p.mean_complexity)) +
          (isNA(p.n_unused) ? "" : stat("unused", p.n_unused)) +
          (tested.length ? stat("tested", `${nDirect + nIndirect}/${fns.length}`) : "") +
          (isNA(p.coverage) ? "" : stat("line coverage", p.coverage + "%")) + `</div>` +
          (kindLine.length ? `<div class="ft-small ft-kinds">${kindLine.map(esc).join(" · ")}` +
            (p.n_dispatch ? ` · ${plural(p.n_dispatch, "dispatch link")}` : "") + `</div>` : "") +
          (p.source === "installed" ? `<div class="ft-muted ft-small">Read from the installed copy: line counts come from deparsed code and there are no file/line numbers. Use <code>prefer_source = TRUE</code> for exact numbers.</div>` : "") +
          (p.description ? `<details class="ft-desc"><summary>Description</summary><p>${rich(p.description)}</p></details>` : "") +
          (hasFiles(data) ? h4(`Files <span class="ft-muted">${arr(data.files.nodes).filter((n) => n.internal).length}</span>`) +
            `<table class="ft-table">${arr(data.files.nodes).filter((n) => n.internal)
              .sort((a, b) => b.loc - a.loc).slice(0, 8).map((n) =>
              `<tr><td><a href="#" class="ft-link" data-go="${esc(fileId(n.name))}">${esc(n.name)}</a></td>` +
              `<td class="ft-num">${plural(n.loc, "line")}</td></tr>`).join("")}</table>` : "") +
          (fns.length ? h4("Largest functions") + fnTable(topLoc, (f) => f.loc) : "") +
          (fns.length ? h4("Most called") +
            (topCalled.length ? fnTable(topCalled, (f) => arr(f.callers).length + "×")
              : `<div class="ft-muted">No internal calls.</div>`) : "") +
          (topComplex.length ? h4(`Most complex <span class="ft-muted" title="Cyclomatic complexity">cyclomatic</span>`) +
            fnTable(topComplex, (f) => f.complexity) : "") +
          (unusedFns.length ? h4(`Unused <span class="ft-muted">${unusedFns.length}</span>`) +
            `<div class="ft-muted ft-small">Not reachable from exported functions, registered methods, hooks or top-level code. Code called with <code>${esc(p.name)}:::</code> from elsewhere also shows here.</div>` +
            linkList(unusedFns, (c) => fnLink(c, "ft-link-warn"), "") : "") +
          (fns.length ? h4("Tests") + tests : "") +
          (!fns.length ? "" : h4("Dependencies used") +
          (deps.length ? `<table class="ft-table">${deps.map((d) =>
            `<tr><td><a href="#" class="ft-link" data-go="${esc(depId(d.package))}">${esc(d.package)}</a>` +
            `${d.field ? ` <span class="ft-muted">${esc(d.field)}</span>` : ""}</td>` +
            `<td class="ft-num">${plural(arr(d.functions).length, "fn")}</td></tr>`).join("")}</table>`
            : `<div class="ft-muted">No calls into other packages found.</div>`) +
          (unusedDeps.length ? `<div class="ft-muted ft-small">Declared but no calls found: ${unusedDeps.map(esc).join(", ")}</div>` : "")) +
          `<div class="ft-hint">Click a ${currentView(data) === "files" ? "file" : "function"} in the graph for its details.</div>`
        );
      }

      function renderFunction(name) {
        const data = state.cache[state.current];
        const f = data.functions[name];
        if (!f) return renderOverview();
        const doc = f.topic && data.docs ? data.docs[f.topic] : null;
        const ext = arr(f.external);
        const byPkg = {};
        ext.forEach((x) => { const p = x.split("::")[0]; (byPkg[p] = byPkg[p] || []).push(x); });
        const codeLines = f.code ? f.code.split("\n").length : 0;
        let docHtml = "";
        if (doc) {
          docHtml += `<div class="ft-h4" role="heading" aria-level="4">Documentation <span class="ft-muted">${esc(doc.topic)}.Rd</span></div>`;
          if (doc.title) docHtml += `<div class="ft-title">${rich(doc.title)}</div>`;
          docHtml += paras(doc.description);
          const args = arr(doc.arguments);
          if (args.length) {
            docHtml += `<div class="ft-h5" role="heading" aria-level="5">Arguments</div><dl class="ft-args">${args.map((a) =>
              `<dt><code>${esc(a.name)}</code></dt><dd>${paras(a.text)}</dd>`).join("")}</dl>`;
          }
          if (arr(doc.value).length) docHtml += `<div class="ft-h5" role="heading" aria-level="5">Value</div>${paras(doc.value)}`;
        } else {
          docHtml = `<div class="ft-h4" role="heading" aria-level="4">Documentation</div><div class="ft-muted">No Rd topic documents this function.</div>`;
        }
        const k = kindOf(f);
        const tag = (t, cls, title) => `<span class="ft-tag ${cls || ""}"${title ? ` title="${esc(title)}"` : ""}>${t}</span>`;
        let kindTag = "";
        if (k === "s3_method" || k === "s4_method") {
          kindTag = tag(`${KIND_LABEL[k]}: <code>${esc(f.generic)}</code> for <code>${esc(f.class)}</code>`);
        } else if (k === "r6_method") {
          kindTag = tag(`R6 <code>${esc(f.r6_class)}</code> ${esc(f.visibility || "")} method`);
        } else if (k !== "function") {
          kindTag = tag(KIND_LABEL[k]);
        }
        const madeBy = f.defined_by === "factory" && f.created_by
          ? tag(`made by <code>${esc(f.created_by)}()</code>`, "", "Created by calling a function that returns a function")
          : f.defined_by === "assign" ? tag("made by <code>assign()</code>") : "";
        const testTag = {
          direct: tag("tested", "ft-tag-ok", "The tests call this function"),
          indirect: tag("tested indirectly", "ft-tag-ok2", "Reached through functions the tests call"),
          none: tag("not tested", "ft-tag-warn", "The tests never reach this function")
        }[f.tested] || "";
        // signature: methods are called through their generic
        const callName = k === "r6_method" ? name
          : (k === "s4_method" || k === "s3_method") && f.generic ? f.generic : name;
        const sig = `${callName}(${f.args || ""})` +
          ((k === "s4_method" || k === "s3_method") && f.class ? `  # ${f.class}` : "");
        const fanIn = f.fan_in ?? arr(f.callers).length, fanOut = f.fan_out ?? arr(f.calls).length;
        const disp = arr(f.dispatches), dispBy = arr(f.dispatched_by), dispFrom = arr(f.dispatched_from);
        let dispHtml = "";
        if (disp.length) {
          dispHtml += h4(`<span class="ft-dot ft-dot-disp"></span>Dispatches to`) +
            linkList(disp, (c) => fnLink(c), "");
        }
        if (dispBy.length || dispFrom.length) {
          dispHtml += h4(`<span class="ft-dot ft-dot-disp"></span>Dispatched by`) +
            `<div class="ft-chips">${dispBy.map((c) => fnLink(c)).join("")}` +
            dispFrom.map((g) => {
              const [pp, nn] = g.split("::");
              return findDep(pp) && arr(findDep(pp).functions).some((x) => x.name === nn)
                ? extLink(g) : `<span class="ft-chip-plain"><span class="ft-muted">${esc(pp)}::</span>${esc(nn)}</span>`;
            }).join("") + `</div>`;
        }
        let where = "";
        if (f.file && !isNA(f.file)) {
          where = `<div class="ft-muted ft-small">R/${esc(f.file)}${f.line && !isNA(f.line) ? ":" + f.line : ""}</div>`;
        } else if (data.package.source === "installed") {
          where = `<div class="ft-muted ft-small">Installed copy: no file or line. Use <code>prefer_source = TRUE</code> for exact numbers.</div>`;
        }
        setPanel(
          `<div class="ft-crumb"><a href="#" data-overview>${esc(state.current)}</a> /</div>` +
          `<div class="ft-h3 ft-fn" role="heading" aria-level="3">${esc(name)}</div>` +
          `<div class="ft-badges">` +
          (f.exported ? tag("exported", "ft-tag-exp") : tag("internal")) + kindTag + madeBy +
          (arr(f.callers).includes(name) ? tag("recursive") : "") +
          (f.unused === true ? tag("unused", "ft-tag-warn", "Nothing exported, registered or hooked reaches this function") : "") +
          testTag +
          `</div>` +
          `<pre class="ft-sig">${esc(sig)}</pre>` +
          `<div class="ft-actions">` + (state.scope === fnId(name)
            ? `<button type="button" class="ft-btn" data-scope="">Show whole package</button>`
            : `<button type="button" class="ft-btn" data-scope="${esc(fnId(name))}" title="Or double-click the function">Focus on neighbourhood</button>`) +
          `</div>` +
          `<div class="ft-stats">${stat("lines of code", f.loc)}` +
          (isNA(f.complexity) ? "" : stat("complexity", f.complexity)) +
          `${stat("fan-in", fanIn)}${stat("fan-out", fanOut)}` +
          (isNA(f.coverage) ? "" : stat("coverage", f.coverage + "%")) + `</div>` +
          where +
          dispHtml +
          `<div class="ft-h4" role="heading" aria-level="4"><span class="ft-dot ft-dot-out"></span>Calls</div>` +
          linkList(arr(f.calls).filter((c) => c !== name), (c) => fnLink(c), "No internal functions.") +
          `<div class="ft-h4" role="heading" aria-level="4"><span class="ft-dot ft-dot-in"></span>Called by</div>` +
          linkList(arr(f.callers).filter((c) => c !== name), (c) => fnLink(c), "Not called by other functions in the package.") +
          `<div class="ft-h4" role="heading" aria-level="4">Uses from dependencies</div>` +
          (ext.length ? Object.keys(byPkg).sort().map((p) =>
            `<div class="ft-dep-group"><div class="ft-dep-name">${esc(p)}</div>` +
            linkList(byPkg[p], extLink, "") + `</div>`).join("")
            : `<div class="ft-muted">None.</div>`) +
          docHtml +
          (f.code ? `<details class="ft-code"><summary>Source code (${plural(codeLines, "line")})</summary>` +
            `<pre><code>${esc(f.code)}</code></pre></details>` : "")
        );
      }

      function renderFile(name) {
        const data = state.cache[state.current];
        const n = fileNode(name);
        if (!n) return renderOverview();
        const es = arr(data.files.edges);
        const out = es.filter((e) => e.from === name && e.to !== name);
        const inn = es.filter((e) => e.to === name && e.from !== name);
        const self = es.find((e) => e.from === name && e.to === name && e.type === "call");
        const target = (e, key) => {
          const other = e[key];
          const t = fileNode(other);
          const link = t && t.internal
            ? `<a href="#" class="ft-link" data-go="${esc(fileId(other))}">${esc(other)}</a>`
            : `<a href="#" class="ft-link ft-link-ext" data-go="${esc(depId(other))}">${esc(other)}</a>`;
          const kind = e.type === "dispatch" ? " <span class=\"ft-muted\">dispatch</span>" : "";
          return `<tr><td>${link}${kind}</td><td class="ft-num">${e.weight}×</td></tr>`;
        };
        const table = (rows, key, empty) => rows.length
          ? `<table class="ft-table">${rows.sort((a, b) => b.weight - a.weight).map((e) => target(e, key)).join("")}</table>`
          : `<div class="ft-muted">${empty}</div>`;
        const fns = arr(n.functions);
        const known = new Set(Object.keys(data.functions || {}));
        setPanel(
          `<div class="ft-crumb"><a href="#" data-overview>${esc(state.current)}</a> /</div>` +
          `<div class="ft-kicker">File</div>` +
          `<div class="ft-h3 ft-fn" role="heading" aria-level="3">R/${esc(name)}</div>` +
          `<button type="button" class="ft-btn" data-scope="${esc(fileId(name))}">Focus on neighbourhood</button>` +
          `<div class="ft-stats">${stat("functions", n.n_functions)}${stat("exported", n.n_exported)}` +
          `${stat("lines of code", n.loc)}` +
          (isNA(n.mean_complexity) ? "" : stat("mean complexity", n.mean_complexity)) + `</div>` +
          (self ? `<div class="ft-small">${plural(self.weight, "call site")} between its own functions.</div>` : "") +
          h4(`<span class="ft-dot ft-dot-out"></span>Calls into`) + table(out, "to", "No other files.") +
          h4(`<span class="ft-dot ft-dot-in"></span>Called from`) + table(inn, "from", "No other files.") +
          (fns.length ? h4(`Functions <span class="ft-muted">${fns.length}</span>`) +
            linkList(fns, (f) => known.has(f) ? fnLink(f) : `<span class="ft-tag">${esc(f)}</span>`, "") : "")
        );
      }

      function findDep(pkg) {
        return arr(state.cache[state.current].deps).find((d) => d.package === pkg);
      }

      function renderExternal(pkg, name) {
        const d = findDep(pkg);
        const g = d ? arr(d.functions).find((x) => x.name === name) : null;
        const callers = g ? arr(g.callers) : [];
        setPanel(
          `<div class="ft-crumb"><a href="#" data-overview>${esc(state.current)}</a> / ` +
          `<a href="#" class="ft-link" data-go="${esc(depId(pkg))}">${esc(pkg)}</a> /</div>` +
          `<div class="ft-h3 ft-fn" role="heading" aria-level="3"><span class="ft-muted">${esc(pkg)}::</span>${esc(name)}</div>` +
          `<div class="ft-badges"><span class="ft-tag">from ${esc(pkg)}</span>` +
          (d && d.field ? `<span class="ft-tag">${esc(d.field)}</span>` : "") + `</div>` +
          `<div class="ft-h4" role="heading" aria-level="4"><span class="ft-dot ft-dot-in"></span>Used by</div>` +
          linkList(callers, (c) => fnLink(c), "—") +
          `<p class="ft-small"><a href="https://rdrr.io/pkg/${encodeURIComponent(pkg)}/man/" target="_blank" rel="noopener">` +
          `${esc(pkg)} reference ↗</a></p>`
        );
      }

      function renderDep(pkg) {
        const d = findDep(pkg);
        if (!d) return renderOverview();
        const fnsUsed = arr(d.functions);
        const users = new Set();
        fnsUsed.forEach((g) => arr(g.callers).forEach((c) => users.add(c)));
        setPanel(
          `<div class="ft-crumb"><a href="#" data-overview>${esc(state.current)}</a> /</div>` +
          `<div class="ft-kicker">Dependency${d.field ? " · " + esc(d.field) : ""}</div>` +
          `<div class="ft-h3" role="heading" aria-level="3">${esc(pkg)}</div>` +
          `<div class="ft-stats">${stat("functions used", fnsUsed.length)}${stat("used by", users.size)}</div>` +
          `<div class="ft-h4" role="heading" aria-level="4">Functions used</div>` +
          `<table class="ft-table">${fnsUsed.map((g) =>
            `<tr><td>${extLink(pkg + "::" + g.name)}</td><td class="ft-num">${arr(g.callers).length}×</td></tr>`).join("")}</table>` +
          `<div class="ft-h4" role="heading" aria-level="4">Used by</div>` + linkList([...users].sort(), (c) => fnLink(c), "—") +
          (state.embedded.has(pkg) || state.choices.includes(pkg)
            ? `<p><button type="button" class="ft-btn" data-open="${esc(pkg)}">Open ${esc(pkg)}’s graph</button></p>` : "") +
          `<p class="ft-small"><a href="https://CRAN.R-project.org/package=${encodeURIComponent(pkg)}" target="_blank" rel="noopener">CRAN page ↗</a></p>`
        );
        const btn = panel.querySelector("[data-open]");
        if (btn) btn.addEventListener("click", () => showPackage(btn.getAttribute("data-open")));
      }

      function checkNarrow(w) {
        root.classList.toggle("ft-narrow", (w || el.clientWidth) < 860);
      }

      const instance = {
        renderValue: function (x) {
          const pk = x.packages || {};
          Object.keys(pk).forEach((k) => { state.cache[k] = pk[k]; state.embedded.add(k); });
          state.choices = arr(x.choices).slice();
          Object.keys(state.cache).forEach((k) => { if (!state.choices.includes(k)) state.choices.push(k); });
          const o = x.options || {};
          state.layout = o.layout in LAYOUTS ? o.layout : "auto";
          layoutSel.value = state.layout;
          state.showDeps = o.show_deps !== false;
          state.scrollZoom = o.scroll_zoom === true;
          if (o.colour_by in COLOUR_BY) state.colourBy = o.colour_by;
          if (o.view === "files" || o.view === "functions") state.view = o.view;
          state.initialFocus = o.focus ? (state.view === "files" ? fileId : fnId)(arr(o.focus)[0]) : null;
          depsBox.checked = state.showDeps;
          search.placeholder = state.choices.length > Object.keys(state.cache).length
            ? `Search ${state.choices.length.toLocaleString()} packages…` : "Switch package…";
          checkNarrow();
          if (x.selected) showPackage(x.selected);
          else setOverlay(`<div>Search for a package to start.</div>`);
          (pending[el.id] || []).forEach(receive);
          delete pending[el.id];
        },
        resize: function (w) {
          checkNarrow(w);
          if (state.cy) state.cy.resize();
        },
        receive: receive,
        getCy: () => state.cy
      };
      if (el.id) registry[el.id] = instance;
      return instance;
    }
  });
})();
