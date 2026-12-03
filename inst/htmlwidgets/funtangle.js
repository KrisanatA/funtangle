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
  // packages with more functions than this open as a map of groups
  const GROUP_AUTO = 80;
  // ... and helpers called by at least this many functions become "hubs"
  const HUB_MIN = 8;
  const HUB_FROM = 60;
  const reducedMotion = () =>
    window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;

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
  const isNA = (v) => v == null || v === "NA" || (typeof v === "number" && isNaN(v));

  // ---- structure: communities, groups and hubs -------------------------------
  // Louvain community detection (modularity, weighted, undirected).
  // `edges` are [i, j, w] over nodes 0..n-1; returns a community per node.
  function louvain(n, edges) {
    let size = n;
    let adj = Array.from({ length: n }, () => new Map());
    edges.forEach(([a, b, w]) => {
      if (a === b) return;
      adj[a].set(b, (adj[a].get(b) || 0) + w);
      adj[b].set(a, (adj[b].get(a) || 0) + w);
    });
    const member = Array.from({ length: n }, (_, i) => i);
    for (let level = 0; level < 10; level++) {
      const k = adj.map((m) => { let s = 0; m.forEach((w) => { s += w; }); return s; });
      const m2 = k.reduce((s, x) => s + x, 0);
      if (!m2) break;
      const comm = Array.from({ length: size }, (_, i) => i);
      const tot = k.slice();
      let movedAny = false;
      for (let pass = 0; pass < 20; pass++) {
        let moved = false;
        for (let i = 0; i < size; i++) {
          const own = comm[i];
          tot[own] -= k[i];
          const wTo = new Map();
          adj[i].forEach((w, j) => { if (j !== i) wTo.set(comm[j], (wTo.get(comm[j]) || 0) + w); });
          let best = own, gain = (wTo.get(own) || 0) - (tot[own] * k[i]) / m2;
          wTo.forEach((w, c) => {
            const g = w - (tot[c] * k[i]) / m2;
            if (g > gain + 1e-12) { gain = g; best = c; }
          });
          comm[i] = best;
          tot[best] += k[i];
          if (best !== own) moved = movedAny = true;
        }
        if (!moved) break;
      }
      if (!movedAny) break;
      const renum = new Map();
      comm.forEach((c) => { if (!renum.has(c)) renum.set(c, renum.size); });
      for (let v = 0; v < n; v++) member[v] = renum.get(comm[member[v]]);
      const next = Array.from({ length: renum.size }, () => new Map());
      adj.forEach((m, i) => m.forEach((w, j) => {
        const a = renum.get(comm[i]), b = renum.get(comm[j]);
        next[a].set(b, (next[a].get(b) || 0) + w);
      }));
      adj = next;
      size = renum.size;
    }
    return member;
  }

  // Everything about a package's structure that does not change while it is
  // shown: which functions are hubs, and how they group by file and cluster.
  function buildModel(data) {
    const fns = vals(data.functions);
    const names = fns.map((f) => f.name).sort();
    const have = new Set(names);
    const byName = {};
    fns.forEach((f) => { byName[f.name] = f; });
    const callers = {};
    names.forEach((nm) => {
      callers[nm] = arr(byName[nm].callers).filter((c) => c !== nm && have.has(c)).length;
    });

    // hubs: helpers so widely called that their arrows would cover the graph
    const hubs = new Set();
    let hubMin = Infinity;
    if (fns.length > HUB_FROM) {
      const fi = names.map((nm) => callers[nm]).sort((a, b) => a - b);
      hubMin = Math.max(HUB_MIN, fi[Math.floor(fi.length * 0.97)] || 0);
      names.forEach((nm) => { if (callers[nm] >= hubMin) hubs.add(nm); });
    }

    const mkGroup = (id, kind, label, title, members) => {
      members.sort();
      const fs = members.map((nm) => byName[nm]);
      return {
        id, kind, label, title, members,
        loc: fs.reduce((s, f) => s + (+f.loc || 0), 0),
        nExported: fs.filter((f) => f.exported).length
      };
    };

    // by file
    const byFile = {};
    let noFile = [];
    names.forEach((nm) => {
      const fl = byName[nm].file;
      if (fl && !isNA(fl)) (byFile[fl] = byFile[fl] || []).push(nm);
      else noFile.push(nm);
    });
    const files = Object.keys(byFile).sort();
    const fileGroups = files.map((fl) => mkGroup("g:file:" + fl, "file", fl, "R/" + fl, byFile[fl]));
    if (noFile.length) fileGroups.push(mkGroup("g:file:", "file", "(no file)", "Functions with no source file", noFile));
    const hasFiles = files.length >= 3 && noFile.length <= 0.25 * names.length &&
      Math.max(0, ...files.map((fl) => byFile[fl].length)) <= 0.6 * names.length;

    // by call-graph cluster; hub arrows are left out or every helper-heavy
    // package would come out as one big cluster
    const idx = {};
    names.forEach((nm, i) => { idx[nm] = i; });
    const E = [], nbrs = names.map(() => []);
    names.forEach((nm) => {
      const f = byName[nm];
      arr(f.calls).concat(arr(f.dispatches)).forEach((c) => {
        if (!have.has(c) || c === nm) return;
        nbrs[idx[nm]].push(idx[c]);
        nbrs[idx[c]].push(idx[nm]);
        if (!hubs.has(c) && !hubs.has(nm)) E.push([idx[nm], idx[c], 1]);
      });
    });
    const memb = louvain(names.length, E);
    const count = {};
    memb.forEach((c) => { count[c] = (count[c] || 0) + 1; });
    // singletons (hubs, functions only hubs connect) join the cluster most of
    // their neighbours are in
    memb.forEach((c, i) => {
      if (count[c] > 1) return;
      const votes = {};
      nbrs[i].forEach((j) => { if (count[memb[j]] > 1) votes[memb[j]] = (votes[memb[j]] || 0) + 1; });
      const best = Object.keys(votes).sort((a, b) => votes[b] - votes[a])[0];
      if (best != null) memb[i] = +best;
    });
    const clusters = {};
    memb.forEach((c, i) => { (clusters[c] = clusters[c] || []).push(names[i]); });
    const loners = [];
    const clusterGroups = [];
    Object.keys(clusters).forEach((c) => {
      const ms = clusters[c];
      if (ms.length < 2) { loners.push(...ms); return; }
      // name a cluster after its best connected member
      const inside = new Set(ms);
      const deg = (nm) => nbrs[idx[nm]].filter((j) => inside.has(names[j])).length +
        (hubs.has(nm) ? -1000 : 0);
      const top = ms.slice().sort((a, b) => deg(b) - deg(a) || a.localeCompare(b))[0];
      clusterGroups.push(mkGroup("g:c:" + top, "cluster", top + " …",
                                 `Cluster around ${top}()`, ms));
    });
    clusterGroups.sort((a, b) => b.members.length - a.members.length);
    if (loners.length) {
      clusterGroups.push(mkGroup("g:c:", "cluster", "unconnected", "Functions with no internal calls", loners));
    }

    const groups = { file: fileGroups, cluster: clusterGroups };
    const groupOf = { file: {}, cluster: {} };
    const groupById = {};
    Object.keys(groups).forEach((mode) => groups[mode].forEach((g) => {
      groupById[g.id] = g;
      g.members.forEach((nm) => { groupOf[mode][nm] = g.id; });
    }));
    return {
      have, byName, callers, hubs, hubMin, groups, groupOf, groupById, hasFiles,
      auto: names.length <= GROUP_AUTO ? "none" : hasFiles ? "file" : "cluster"
    };
  }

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
    // a dependency drawn as one box
    { selector: "node.dep.shut", style: {
      "width": "data(w)", "height": "data(h)", "padding": 0, "min-width": 0,
      "text-valign": "center", "text-margin-y": 0, "text-wrap": "wrap", "line-height": 1.35,
      "background-color": "#e6e6e6", "border-color": "#bdbdbd", "color": "#5f5f5f", "font-weight": "normal"
    } },
    // a group of functions (a file or a cluster), closed ...
    { selector: "node.grp", style: {
      "width": "data(w)", "height": "data(h)", "text-wrap": "wrap", "line-height": 1.35,
      "background-color": "#ffffff", "border-color": "#3b6fd4", "border-width": 2, "color": "#1d3b78",
      "font-size": 12
    } },
    { selector: "node.grp.has-exp", style: { "background-color": "#dfe8fa" } },
    // ... with its functions shown inside it ("Colour by" splits the fill)
    { selector: "node.grp.cbg", style: {
      "background-fill": "linear-gradient", "background-gradient-direction": "to-right",
      "background-gradient-stop-colors": "data(gStops)", "background-gradient-stop-positions": "data(gPos)",
      "color": "#1f2430", "text-background-color": "#ffffff", "text-background-opacity": 0.85,
      "text-background-padding": 2, "text-background-shape": "round-rectangle"
    } },
    { selector: "node.grp.open", style: {
      "background-fill": "solid", "background-color": "#f3f6fc", "background-opacity": 1,
      "border-color": "#9fb6e4", "border-width": 1.5, "border-style": "solid",
      "text-valign": "top", "text-halign": "center", "text-margin-y": 17, "padding": 16,
      "color": "#4a68a8", "font-size": 11, "font-weight": "bold", "text-background-opacity": 0
    } },
    { selector: "edge", style: {
      "curve-style": "bezier", "width": "data(lw)", "line-color": "#a3b3d3",
      "target-arrow-shape": "triangle", "target-arrow-color": "#a3b3d3", "arrow-scale": 0.8,
      "transition-property": "opacity", "transition-duration": "120ms"
    } },
    // merged arrows between groups: thicker the more calls they stand for
    { selector: "edge.agg", style: { "line-color": "#8fa3cc", "target-arrow-color": "#8fa3cc", "arrow-scale": 0.9 } },
    // arrows into hubs only show when one end is selected (or on request)
    { selector: "edge.hub", style: { "display": "none" } },
    { selector: "edge.hub.show", style: { "display": "element", "line-style": "dashed" } },
    { selector: "node.fn.hub", style: {
      "underlay-color": "#f0a830", "underlay-opacity": 0.35, "underlay-padding": 5,
      "underlay-shape": "round-rectangle"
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
        scope: null, scopeDepth: 2, loading: null, colourBy: "type", view: "functions",
        // grouping: "auto", "file", "cluster" or "none"; groups shown open
        groupBy: "auto", expanded: new Set(), depsOpen: new Set(), showHubEdges: false,
        models: {}, dir: null, history: []
      };
      const model = () => {
        const nm = state.current;
        if (!nm || !state.cache[nm]) return null;
        return state.models[nm] || (state.models[nm] = buildModel(state.cache[nm]));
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

      const groupSel = h("select", "ft-group");
      groupSel.setAttribute("aria-label", "Group functions by");
      groupSel.title = "Group functions into boxes; double-click a box to open it";
      [["auto", "Group: auto"], ["file", "Group: file"], ["cluster", "Group: cluster"], ["none", "Group: none"]]
        .forEach(([v, l]) => groupSel.append(new Option(l, v)));

      // less used switches live in a small menu
      const viewMenu = h("details", "ft-menu");
      viewMenu.innerHTML =
        '<summary class="ft-btn" title="More view options">View</summary><div class="ft-menu-body">' +
        '<label class="ft-toggle"><input type="checkbox" data-opt="deps" checked> Dependencies</label>' +
        '<label class="ft-toggle"><input type="checkbox" data-opt="iso"> Hide unconnected</label>' +
        '<label class="ft-toggle" title="Arrows into helpers called from all over the package, and into dependency boxes. Off: they show only for the selected function."><input type="checkbox" data-opt="hubs"> All arrows into helpers and dependencies</label>' +
        '<hr><button type="button" class="ft-btn" data-act="expand">Open all groups</button>' +
        '<button type="button" class="ft-btn" data-act="collapse">Close all groups</button></div>';
      const depsBox = viewMenu.querySelector('[data-opt="deps"]');
      const isoBox = viewMenu.querySelector('[data-opt="iso"]');
      const hubBox = viewMenu.querySelector('[data-opt="hubs"]');
      const expandAllBtn = viewMenu.querySelector('[data-act="expand"]');
      const collapseAllBtn = viewMenu.querySelector('[data-act="collapse"]');

      const panelBtn = h("button", "ft-btn", "Details");
      panelBtn.type = "button";
      panelBtn.title = "Show or hide the details panel";

      const backBtn = h("button", "ft-btn ft-back", "← Back");
      backBtn.type = "button";
      backBtn.title = "Undo the last open, close or focus (Backspace)";
      backBtn.addEventListener("click", () => goBack());

      // "Neighbourhood of f · depth − 2 + ✕"
      const scopeChip = h("span", "ft-scope");
      scopeChip.innerHTML = '<span class="ft-scope-name"></span>' +
        '<span class="ft-scope-depth" title="Steps either way">depth ' +
        '<button type="button" data-d="-1" aria-label="Fewer steps">−</button>' +
        '<b></b><button type="button" data-d="1" aria-label="More steps">+</button></span>' +
        '<button type="button" class="ft-scope-x" title="Show the whole package again" aria-label="Show the whole package again">✕</button>';
      scopeChip.querySelector(".ft-scope-x").addEventListener("click", () => setScope(null));
      scopeChip.querySelectorAll("[data-d]").forEach((b) => b.addEventListener("click", () => {
        const d = Math.max(1, Math.min(6, state.scopeDepth + +b.getAttribute("data-d")));
        if (d === state.scopeDepth) return;
        pushHistory();
        state.scopeDepth = d;
        draw(state.scope);
      }));

      bar.append(combo, viewSel, filter, groupSel, layoutSel, colourSel, viewMenu, backBtn, scopeChip,
                 h("span", "ft-spacer"), panelBtn);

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
          const fresh = state.current !== name;
          state.current = name;
          if (fresh) resetView();
          state.loading = null;
          setOverlay(null);
          // open on the requested function the first time only
          const f0 = state.initialFocus;
          state.initialFocus = null;
          if (f0) openGroupOf(f0);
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
      // a box standing for many functions: a group or a dependency
      function boxSize(lines, loc) {
        const w = Math.max(70, Math.max(...lines.map((l) => l.length)) * 7.2 + 26);
        const hgt = 16 * lines.length + 14 + Math.min(34, Math.sqrt(Math.max(0, loc || 0)) * 0.9);
        return { w, h: hgt };
      }

      // how functions are grouped right now ("none" while focused on one)
      function groupMode() {
        const m = model();
        if (!m || state.scope || currentView(state.cache[state.current]) === "files") return "none";
        let g = state.groupBy === "auto" ? m.auto : state.groupBy;
        if (g === "file" && !m.hasFiles) g = "cluster";
        return g;
      }

      function resetView() {
        const data = state.cache[state.current];
        const m = model();
        state.scope = null;
        state.expanded = new Set();
        state.history = [];
        state.dir = null;
        // small packages show the functions used from each dependency; big
        // ones start with one box per dependency
        const nExt = arr(data && data.deps).reduce((s, d) => s + arr(d.functions).length, 0);
        state.depsOpen = new Set(m && m.auto === "none" && nExt <= 40
          ? arr(data.deps).map((d) => d.package) : []);
        syncBack();
      }

      // ---- history (Back) ----
      function pushHistory() {
        state.history.push({
          view: state.view, scope: state.scope, scopeDepth: state.scopeDepth, expanded: new Set(state.expanded),
          depsOpen: new Set(state.depsOpen), focus: state.focus
        });
        if (state.history.length > 50) state.history.shift();
        syncBack();
      }
      function goBack() {
        const s = state.history.pop();
        syncBack();
        if (!s) return;
        if (s.view && s.view !== state.view) state.dir = null;
        Object.assign(state, { view: s.view || state.view, scope: s.scope, scopeDepth: s.scopeDepth,
                               expanded: s.expanded, depsOpen: s.depsOpen });
        draw(s.focus, { animate: true });
      }
      function syncBack() { backBtn.style.display = state.history.length ? "" : "none"; }

      // make a function visible: open the group or dependency holding it.
      // Returns whether anything changed.
      function openGroupOf(id) {
        const m = model();
        if (!m) return false;
        if (id.startsWith("f:")) {
          const mode = groupMode();
          const g = mode !== "none" && m.groupOf[mode][id.slice(2)];
          if (g && !state.expanded.has(g)) { state.expanded.add(g); return true; }
        } else if (id.startsWith("x:")) {
          const pkg = id.slice(2).split("::")[0];
          if (!state.depsOpen.has(pkg)) { state.depsOpen.add(pkg); return true; }
        }
        return false;
      }

      function toggleGroup(gid, want) {
        const open = want == null ? !state.expanded.has(gid) : want;
        if (open === state.expanded.has(gid)) return;
        pushHistory();
        if (open) state.expanded.add(gid); else state.expanded.delete(gid);
        draw(gid, { animate: true, zoomTo: gid });
      }
      function toggleDep(pkg, want) {
        const open = want == null ? !state.depsOpen.has(pkg) : want;
        if (open === state.depsOpen.has(pkg)) return;
        pushHistory();
        if (open) state.depsOpen.add(pkg); else state.depsOpen.delete(pkg);
        draw(depId(pkg), { animate: true, zoomTo: depId(pkg) });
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
          const width = Math.min(8, 1.2 + Math.log2(Math.max(1, e.weight || 1)) * 1.3);
          edges.push({ group: "edges", classes: cls + " fw",
                       data: { id: "fe:" + e.from + "->" + e.to + ":" + e.type, source: src, target: tgt,
                               type: e.type, weight: e.weight, pairs: e.n_pairs, width, lw: width } });
        });
        let all = nodes.concat(edges);
        if (state.scope) all = neighbourhood(all, state.scope, state.scopeDepth);
        if (state.hideIsolated) all = dropIsolated(all);
        return all;
      }

      function buildElements(data) {
        if (currentView(data) === "files") return buildFileElements(data);
        const m = model();
        const mode = groupMode();
        const groupOf = mode !== "none" ? m.groupOf[mode] : {};
        const fns = vals(data.functions);
        const have = m.have;
        const open = (g) => state.expanded.has(g);
        // the node that stands for a function: itself, or its closed group
        const rep = (nm) => { const g = groupOf[nm]; return g && !open(g) ? g : fnId(nm); };
        const nodes = [], edges = [];
        if (mode !== "none") {
          m.groups[mode].forEach((g) => {
            if (open(g.id)) {
              nodes.push({ group: "nodes", classes: "grp open",
                           data: { id: g.id, label: g.label, kind: "grp", gid: g.id } });
            } else {
              const lines = [g.label, plural(g.members.length, "function")];
              nodes.push({ group: "nodes", classes: "grp" + (g.nExported ? " has-exp" : ""),
                           data: Object.assign({ id: g.id, label: lines.join("\n"), kind: "grp", gid: g.id },
                                               boxSize(lines, g.loc)) });
            }
          });
        }
        fns.forEach((f) => {
          const g = groupOf[f.name];
          if (g && !open(g)) return;
          const rec = arr(f.calls).includes(f.name);
          const cls = ["fn", f.exported ? "exported" : "internal", kindOf(f), rec ? "recursive" : "",
                       f.unused === true ? "unused" : "", m.hubs.has(f.name) ? "hub" : ""].join(" ");
          const d = Object.assign({ id: fnId(f.name), label: f.name, kind: "fn", name: f.name },
                                  nodeSize(f.name, f.loc, false));
          if (g) d.parent = g;
          nodes.push({ group: "nodes", classes: cls, data: d });
        });

        // arrows, merged when several calls join the same two boxes
        const agg = new Map();
        const link = (cls, prefix, s, t, hub) => {
          if (s === t) return; // within a closed group, or recursion
          const key = prefix + s + "->" + t;
          let e = agg.get(key);
          if (!e) agg.set(key, (e = { cls, key, s, t, n: 0, nHub: 0 }));
          e.n++;
          if (hub) e.nHub++;
        };
        fns.forEach((f) => {
          const s = rep(f.name);
          arr(f.calls).forEach((c) => {
            if (have.has(c) && c !== f.name) link("int", "e:", s, rep(c), m.hubs.has(c));
          });
          // a generic dispatches to its methods
          arr(f.dispatches).forEach((c) => {
            if (have.has(c) && c !== f.name) link("dispatch", "d:", s, rep(c), false);
          });
        });
        if (state.showDeps) {
          arr(data.deps).forEach((d) => {
            const pid = depId(d.package);
            const gs = arr(d.functions);
            if (state.depsOpen.has(d.package)) {
              nodes.push({ group: "nodes", classes: "dep",
                           data: { id: pid, label: d.package, kind: "dep", pkg: d.package } });
              gs.forEach((g) => {
                const id = extId(d.package, g.name);
                nodes.push({ group: "nodes", classes: "ext",
                             data: Object.assign({ id, label: g.name, kind: "ext", pkg: d.package,
                                                   name: g.name, parent: pid },
                                                 nodeSize(g.name, 0, true)) });
                arr(g.callers).forEach((c) => { if (have.has(c)) link("ext", "y:", rep(c), id, false); });
              });
            } else {
              const lines = [d.package, plural(gs.length, "function")];
              nodes.push({ group: "nodes", classes: "dep shut",
                           data: Object.assign({ id: pid, label: lines.join("\n"), kind: "dep", pkg: d.package },
                                               boxSize(lines, 0)) });
              gs.forEach((g) => arr(g.callers).forEach((c) => {
                if (have.has(c)) link("ext", "y:", rep(c), pid, false);
              }));
            }
          });
        }
        agg.forEach((e) => {
          const merged = e.n > 1 || !e.s.startsWith("f:") || !/^[fx]:/.test(e.t);
          // arrows into hubs and into closed dependency boxes are "quiet":
          // drawn only for the selection. In a neighbourhood all are drawn.
          const hub = !state.scope && ((e.cls === "int" && e.nHub === e.n) || e.t.startsWith("p:"));
          edges.push({ group: "edges", classes: [e.cls, merged ? "agg" : "", hub ? "hub" : ""].join(" "),
                       data: { id: e.key, source: e.s, target: e.t, n: e.n,
                               lw: e.n > 1 ? Math.min(7, 1.2 + Math.log2(e.n) * 1.1) : 1.2 } });
        });

        let all = nodes.concat(edges);
        if (state.scope) all = neighbourhood(all, state.scope, state.scopeDepth, new Set([...m.hubs].map(fnId)));
        if (state.hideIsolated) all = dropIsolated(all);
        return all;
      }

      // drop functions with no arrows, and boxes left empty
      function dropIsolated(all) {
        const ns = all.filter((e) => e.group === "nodes"), es = all.filter((e) => e.group === "edges");
        const parentIds = new Set(ns.filter((n) => n.data.parent).map((n) => n.data.parent));
        const deg = {};
        es.forEach((e) => {
          if (e.data.source === e.data.target) return;
          deg[e.data.source] = 1; deg[e.data.target] = 1;
        });
        const leaves = ns.filter((n) => !parentIds.has(n.data.id) && deg[n.data.id]);
        const keptParents = new Set(leaves.filter((n) => n.data.parent).map((n) => n.data.parent));
        const kept = ns.filter((n) => (parentIds.has(n.data.id) ? keptParents.has(n.data.id) : deg[n.data.id]));
        const ids = new Set(kept.map((n) => n.data.id));
        return kept.concat(es.filter((e) => ids.has(e.data.source) && ids.has(e.data.target)));
      }

      // callers and callees of `id`, up to `depth` steps either way. The
      // walk does not continue through hubs: two steps from anything that
      // calls stop() would otherwise be the whole package.
      function neighbourhood(all, id, depth, hubIds) {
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
            frontier.forEach((n) => {
              if (n !== id && hubIds && hubIds.has(n)) return;
              (adj[n] || []).forEach((m) => {
                if (!keep.has(m)) { keep.add(m); next.push(m); }
              });
            });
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
        if (id === state.scope) return;
        pushHistory();
        state.scope = id;
        draw(id, { animate: true });
      }

      function colourScheme() {
        const fns = vals((state.cache[state.current] || {}).functions);
        const s = COLOUR_BY[state.colourBy];
        return s && s.bins && s.has(fns) ? s : null;
      }

      // colour function nodes by the chosen measure (no relayout needed);
      // a closed group's fill is split by the share of its functions in each bin
      function applyColours() {
        const cy = state.cy, data = state.cache[state.current], m = model();
        if (!cy || !data) return;
        const s = colourScheme();
        cy.batch(() => {
          cy.nodes(".fn").forEach((n) => {
            if (!s) { n.removeClass("cb"); return; }
            const f = data.functions[n.data("name")] || {};
            const i = s.bin(f);
            const [, bg, fg] = i == null ? NA_BIN : s.bins[i];
            n.data({ cb: bg, cbText: fg, cbBorder: f.exported ? "#1d3b78" : "#8c96ad" });
            n.addClass("cb");
          });
          cy.nodes(".grp").forEach((n) => {
            const g = m.groupById[n.id()];
            if (!s || !g || n.hasClass("open")) { n.removeClass("cbg"); return; }
            const counts = new Array(s.bins.length + 1).fill(0);
            g.members.forEach((nm) => {
              const i = s.bin(data.functions[nm] || {});
              counts[i == null ? s.bins.length : i]++;
            });
            const cols = [], pos = [];
            let at = 0;
            counts.forEach((c, i) => {
              if (!c) return;
              const col = (i === s.bins.length ? NA_BIN : s.bins[i])[1];
              const end = at + (100 * c) / g.members.length;
              cols.push(col, col);
              pos.push(at.toFixed(1) + "%", end.toFixed(1) + "%");
              at = end;
            });
            n.data({ gStops: cols.join(" "), gPos: pos.join(" ") });
            n.addClass("cbg");
          });
        });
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

      function syncGroupSel() {
        const m = model();
        const fileOpt = groupSel.querySelector('option[value="file"]');
        fileOpt.disabled = !(m && m.hasFiles);
        fileOpt.title = fileOpt.disabled
          ? "No source files: read the package from source (prefer_source = TRUE)" : "";
        groupSel.options[0].textContent = "Group: auto" + (m ? ` (${m.auto})` : "");
        groupSel.value = state.groupBy;
        groupSel.disabled = currentView(state.cache[state.current] || {}) === "files";
        hubBox.checked = state.showHubEdges;
        depsBox.checked = state.showDeps;
        isoBox.checked = state.hideIsolated;
      }

      function renderLegend() {
        const data = state.cache[state.current];
        if (!data) { legend.innerHTML = ""; return; }
        const fns = vals(data.functions);
        const m = model();
        const s = colourScheme();
        const cy = state.cy;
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
          if (cy && cy.nodes(".grp").not(".open").length) {
            html += `<span class="ft-legend-note">groups: share of their functions</span>`;
          }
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
        }
        const mode = groupMode();
        if (mode !== "none") {
          html += sw("", mode === "file" ? "file (double-click to open)" : "cluster (double-click to open)", "ft-sw-grp");
        }
        if (m && m.hubs.size && !state.scope) {
          html += `<span title="Called by ${m.hubMin} or more functions">` +
            `<i class="ft-sw ft-sw-hub"></i>${state.showHubEdges ? "helper hub" : "helper hub (arrows on select)"}</span>`;
        }
        if (cy && cy.edges(".agg").length) html += `<span class="ft-legend-note">thicker arrow = more calls</span>`;
        else if (!s) html += `<span class="ft-legend-note">box height ∝ lines of code</span>`;
        legend.innerHTML = html;
      }

      // "auto": layered dagre for small graphs and neighbourhoods (callers
      // on one side, callees on the other); fcose for maps of groups, where
      // it gives fewer crossings and shorter arrows, and for big graphs
      function layoutName() {
        if (state.layout !== "auto") return state.layout;
        const n = state.cy ? state.cy.nodes().length : 0;
        if (state.scope) return n > BIG ? "fcose" : "dagre";
        return n > BIG || groupMode() !== "none" ? "fcose" : "dagre";
      }

      // dagre puts every function of a dependency in the same rank, i.e. one
      // long column (LR) or row (TB), and lines everything else up against it.
      // So big dependency boxes are swapped for a placeholder the size of a
      // packed grid while dagre runs, and their functions are then laid out
      // in that grid, ordered by where their callers are. Arrows into hubs
      // are left out: they would drag every caller towards the helpers.
      function dagreOnce(dir) {
        const cy = state.cy;
        const lr = dir === "LR";
        // every open dependency box: dagre does not leave room for a
        // compound node's padding, so small boxes would overlap their
        // neighbours too
        const big = cy.nodes(".dep").filter((p) => p.children().length > 0);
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
          // the placeholder is as big as the box will be: grid + padding
          const pad = 2 * 18 + 8;
          proxyEls.push({ group: "nodes", classes: "proxy",
                          data: { id, label: "", w: cols * cw + pad, h: rows * ch + pad } });
          const seen = new Set();
          kids.incomers("node").forEach((c) => {
            if ((c.isChild() && c.parent().same(p)) || seen.has(c.id())) return;
            seen.add(c.id());
            proxyEls.push({ group: "edges", classes: "proxy",
                            data: { id: id + "<" + c.id(), source: c.id(), target: id, lw: 1 } });
          });
        });
        const added = cy.add(proxyEls);
        const hidden = big.union(big.children()).union(big.children().connectedEdges())
          .union(cy.edges(".hub")).union(bandNodes());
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
        // functions only hubs connect would sit wherever dagre dropped them
        removeOverlaps(cy.nodes().filter((n) => !n.isParent()).not(bandNodes()));
        placeBand();
      }

      // closed dependency boxes whose arrows are quiet are not laid out with
      // the rest: they line up in a band beside the graph, each across from
      // the functions that use it
      function bandNodes() {
        const cy = state.cy;
        return state.scope ? cy.collection()
          : cy.nodes(".dep.shut").filter((d) => d.incomers("edge").every((e) => e.hasClass("hub")));
      }
      function placeBand() {
        const cy = state.cy, band = bandNodes();
        if (!band.length) return;
        const rest = cy.nodes().not(band);
        const bb = rest.length ? rest.boundingBox() : { x1: 0, y1: 0, x2: 0, y2: 0, w: 0, h: 0 };
        // a tall graph gets the band on its right, a wide one below it
        const right = bb.w / Math.max(1, cy.width()) < bb.h / Math.max(1, cy.height());
        const key = right ? "y" : "x";
        const mid = right ? bb.y1 + bb.h / 2 : bb.x1 + bb.w / 2;
        const at = (d) => {
          const inc = d.incomers("node");
          return inc.length ? inc.reduce((s, n) => s + n.position(key), 0) / inc.length : mid;
        };
        const items = band.toArray().map((d) => [d, at(d)]).sort((a, b) => a[1] - b[1]);
        const gap = 10, off = 70;
        if (right) {
          const maxY = Math.max(bb.y2, bb.y1 + 240);
          let x = bb.x2 + off, y = bb.y1, colW = 0;
          items.forEach(([d]) => {
            const w = d.outerWidth(), hh = d.outerHeight();
            if (y + hh > maxY && y > bb.y1) { x += colW + gap; y = bb.y1; colW = 0; }
            d.position({ x: x + w / 2, y: y + hh / 2 });
            y += hh + gap;
            colW = Math.max(colW, w);
          });
        } else {
          const maxX = Math.max(bb.x2, bb.x1 + 400);
          let x = bb.x1, y = bb.y2 + off, rowH = 0;
          items.forEach(([d]) => {
            const w = d.outerWidth(), hh = d.outerHeight();
            if (x + w > maxX && x > bb.x1) { y += rowH + gap; x = bb.x1; rowH = 0; }
            d.position({ x: x + w / 2, y: y + hh / 2 });
            x += w + gap;
            rowH = Math.max(rowH, hh);
          });
        }
      }

      // run dagre left-to-right and top-to-bottom and keep whichever fits the
      // view better (preferring left-to-right). Once chosen, the direction is
      // kept while groups are opened and closed, so the picture stays put.
      function runDagre(lock) {
        const cy = state.cy;
        if (lock && state.dir) { dagreOnce(state.dir); return; }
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
            best = { zoom, pos, dir };
          }
        });
        leaves.positions((n) => best.pos[n.id()]);
        if (lock) state.dir = best.dir;
      }

      // A small seeded generator: force layouts start from random positions,
      // and seeding them gives the same picture every time a page loads
      function seeded(seed) {
        let t = seed >>> 0;
        return () => {
          t = (t + 0x6D2B79F5) >>> 0;
          let r = Math.imul(t ^ (t >>> 15), 1 | t);
          r = (r + Math.imul(r ^ (r >>> 7), 61 | r)) ^ r;
          return ((r ^ (r >>> 14)) >>> 0) / 4294967296;
        };
      }
      function withSeed(seed, fn) {
        const rnd = Math.random;
        Math.random = seeded(seed);
        try { return fn(); } finally { Math.random = rnd; }
      }
      // number of crossing arrows (straight-line approximation)
      function crossings(edges) {
        const seg = edges.map((e) => {
          const a = e.source().position(), b = e.target().position();
          return [a.x, a.y, b.x, b.y, e.source().id(), e.target().id()];
        });
        const ccw = (ax, ay, bx, by, cx, cy) => (cy - ay) * (bx - ax) > (by - ay) * (cx - ax);
        let n = 0;
        for (let i = 0; i < seg.length; i++) {
          for (let j = i + 1; j < seg.length; j++) {
            const p = seg[i], q = seg[j];
            if (p[4] === q[4] || p[4] === q[5] || p[5] === q[4] || p[5] === q[5]) continue;
            if (ccw(p[0], p[1], q[0], q[1], q[2], q[3]) !== ccw(p[2], p[3], q[0], q[1], q[2], q[3]) &&
                ccw(p[0], p[1], p[2], p[3], q[0], q[1]) !== ccw(p[0], p[1], p[2], p[3], q[2], q[3])) n++;
          }
        }
        return n;
      }

      // force-directed layouts let wide boxes overlap; push them apart
      function removeOverlaps(nodes) {
        const items = nodes.map((n) => {
          const p = n.position(), bb = n.boundingBox({ includeLabels: false });
          return { n, x: p.x, y: p.y, w: bb.w / 2 + 4, h: bb.h / 2 + 3 };
        });
        for (let it = 0; it < 300; it++) {
          let moved = false;
          items.sort((a, b) => (a.x - a.w) - (b.x - b.w));
          for (let i = 0; i < items.length; i++) {
            const a = items[i];
            for (let j = i + 1; j < items.length; j++) {
              const b = items[j];
              if (b.x - b.w >= a.x + a.w) break;
              const ox = a.w + b.w - Math.abs(a.x - b.x), oy = a.h + b.h - Math.abs(a.y - b.y);
              if (ox <= 0 || oy <= 0) continue;
              moved = true;
              if (oy < ox) {
                const d = (oy / 2 + 0.5) * (a.y <= b.y ? 1 : -1);
                a.y -= d; b.y += d;
              } else {
                const d = (ox / 2 + 0.5) * (a.x <= b.x ? 1 : -1);
                a.x -= d; b.x += d;
              }
            }
          }
          if (!moved) break;
        }
        items.forEach((i) => i.n.position({ x: i.x, y: i.y }));
      }

      // the viewport that shows `eles`, at a zoom where labels stay readable
      function viewFor(eles, minZoom) {
        const cy = state.cy, W = cy.width(), H = cy.height();
        const bb = eles.boundingBox();
        let z = Math.min((W - 48) / Math.max(bb.w, 1), (H - 48) / Math.max(bb.h, 1));
        z = Math.min(1.6, Math.max(z, minZoom == null ? READABLE : minZoom));
        return { zoom: z, pan: { x: W / 2 - z * (bb.x1 + bb.w / 2), y: H / 2 - z * (bb.y1 + bb.h / 2) } };
      }
      function viewForId(id) {
        const cy = state.cy, n = cy.getElementById(id);
        if (n.empty()) return readableTarget();
        if (n.isParent()) return viewFor(n);
        // the function with its callers and callees, centred on the function
        const t = viewFor(n.union(n.connectedEdges().connectedNodes()));
        t.zoom = Math.min(t.zoom, 1.2);
        const p = n.position();
        t.pan = { x: cy.width() / 2 - t.zoom * p.x, y: cy.height() / 2 - t.zoom * p.y };
        return t;
      }
      // fit the graph if it stays readable; otherwise a readable zoom around
      // the most connected function, from where the user can pan or press Fit
      function readableTarget() {
        const cy = state.cy, all = cy.elements(":visible");
        const bb = all.boundingBox();
        const fit = Math.min((cy.width() - 48) / Math.max(bb.w, 1), (cy.height() - 48) / Math.max(bb.h, 1));
        if (fit >= READABLE) return viewFor(all);
        const cand = cy.nodes(".fn, .grp").filter((n) => !n.isParent());
        const hub = cand.length ? cand.max((n) => n.degree()).ele : cy.nodes()[0];
        const t = viewFor(hub, READABLE);
        t.zoom = READABLE;
        const p = hub.position();
        t.pan = { x: cy.width() / 2 - READABLE * p.x, y: cy.height() / 2 - READABLE * p.y };
        t.clipped = true;
        return t;
      }
      function readableView() {
        const t = readableTarget();
        state.cy.viewport(t);
        if (t.clipped) flash("Zoomed in to keep labels readable. Press ⤢ to see the whole graph.");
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
        flash("Use Ctrl + scroll (⌘ + scroll on a Mac) or pinch to zoom.");
      }, { capture: true });

      // where each node of the new graph starts its move from: where it was,
      // or where the box that held it was (a group opening), or the middle
      // of the functions it now holds (a group closing)
      function startPositions(prev) {
        const cy = state.cy, m = model();
        const start = {};
        const mid = (ps) => ps.length
          ? { x: ps.reduce((s, p) => s + p.x, 0) / ps.length, y: ps.reduce((s, p) => s + p.y, 0) / ps.length }
          : null;
        let k = 0;
        // a small spiral, so that siblings do not start on the same spot
        const jitter = (p) => { k++; const a = k * 2.4, r = 3 * Math.sqrt(k); return { x: p.x + r * Math.cos(a), y: p.y + r * Math.sin(a) }; };
        cy.nodes().filter((n) => !n.isParent()).forEach((n) => {
          const id = n.id();
          let p = prev.pos[id];
          if (!p && id.startsWith("f:")) {
            const g = prev.groupOf && prev.groupOf[id.slice(2)];
            if (g && prev.pos[g]) p = jitter(prev.pos[g]);
          } else if (!p && id.startsWith("x:")) {
            const d = prev.pos[depId(id.slice(2).split("::")[0])];
            if (d) p = jitter(d);
          } else if (!p && id.startsWith("g:") && m.groupById[id]) {
            p = mid(m.groupById[id].members.map((nm) => prev.pos[fnId(nm)]).filter(Boolean));
          } else if (!p && id.startsWith("p:")) {
            const pre = "x:" + id.slice(2) + "::";
            p = mid(Object.keys(prev.pos).filter((q) => q.startsWith(pre)).map((q) => prev.pos[q]));
          }
          if (p) start[id] = p;
        });
        return start;
      }

      // move nodes from where they were to where the layout put them, and the
      // viewport from where it was to `target`
      function transition(start, prevView, target, done) {
        const cy = state.cy;
        const leaves = cy.nodes().filter((n) => !n.isParent());
        if (!start || !prevView || reducedMotion() || leaves.length > 1500) {
          cy.viewport(target);
          if (done) done();
          return;
        }
        const final = {};
        leaves.forEach((n) => { final[n.id()] = Object.assign({}, n.position()); });
        leaves.positions((n) => start[n.id()] || final[n.id()]);
        cy.viewport(prevView);
        const opts = { duration: 450, easing: "ease-in-out-cubic" };
        leaves.forEach((n) => n.animate({ position: final[n.id()] }, opts));
        cy.animate({ zoom: target.zoom, pan: target.pan },
                   Object.assign({}, opts, { complete: () => { if (done) done(); } }));
      }

      function runLayout(prev, after, incremental) {
        const cy = state.cy;
        if (!cy) return;
        const name = layoutName();
        const go = () => {
          if (cy !== state.cy) return; // redrawn meanwhile
          const t0 = performance.now();
          const leaves = cy.nodes().filter((n) => !n.isParent());
          const start = prev ? startPositions(prev) : null;
          // incremental force layouts start from the old positions
          if (start) leaves.positions((n) => start[n.id()] || n.position());
          try {
            if (name === "dagre") runDagre(!state.scope);
            else {
              const band = bandNodes();
              // arrows into hubs pull only weakly, so that functions that
              // just call helpers stay near them without knotting the rest
              const weak = name === "fcose"
                ? cy.edges(".hub").filter((e) => !e.target().hasClass("dep")) : cy.collection();
              const len = groupMode() === "none" ? 55 : 75;
              const eles = cy.elements().not("edge.hub").union(weak).not(band);
              // opening or closing a box: start from the old picture
              const fromOld = start && incremental && name === "fcose";
              const opts = Object.assign({}, LAYOUTS[name], { fit: false, animate: false },
                name === "fcose" ? {
                  quality: leaves.length <= 400 ? "proof" : "default",
                  edgeElasticity: (e) => (e.hasClass("hub") ? 0.05 : 0.45),
                  idealEdgeLength: (e) => (e.hasClass("hub") ? 200 : len)
                } : {},
                fromOld ? { randomize: false } : {});
              const once = (seed) => withSeed(seed, () => {
                if (fromOld) leaves.positions((n) => start[n.id()] || n.position());
                eles.layout(opts).run();
                removeOverlaps(leaves.not(band));
              });
              // small graphs: try a few starts and keep the one with the
              // fewest crossing arrows
              const tries = fromOld ? 1 : leaves.length <= 150 ? 8 : leaves.length <= 400 ? 3 : 1;
              let best = null;
              for (let k = 1; k <= tries; k++) {
                once(k);
                if (tries === 1) break;
                const c = crossings(cy.edges().not(".hub"));
                if (!best || c < best.c) {
                  const pos = {};
                  leaves.forEach((n) => { pos[n.id()] = Object.assign({}, n.position()); });
                  best = { c, pos };
                }
              }
              if (best) leaves.positions((n) => best.pos[n.id()]);
              placeBand();
            }
          } catch (err) {
            console.warn("funtangle: layout failed, falling back to grid", err);
            cy.layout({ name: "grid", fit: false }).run();
          }
          state.layoutMs = Math.round(performance.now() - t0);
          if (!state.loading) setOverlay(null);
          after(start);
        };
        if (cy.nodes().length > BIG) {
          // let the browser paint the notice before the (blocking) layout runs
          setOverlay(`<div class="ft-spinner"></div><div>Laying out ${cy.nodes().length} nodes…</div>`);
          setTimeout(go, 30);
        } else go();
      }

      // (re)draw the current package. `opts.animate` moves nodes from where
      // they were; `opts.zoomTo` is the element to bring into view.
      function draw(focusId, opts) {
        opts = opts || {};
        const data = state.cache[state.current];
        if (!data) return;
        let prev = null;
        if (state.cy && opts.animate) {
          prev = { pos: {}, view: { zoom: state.cy.zoom(), pan: Object.assign({}, state.cy.pan()) },
                   groupOf: null };
          state.cy.nodes().forEach((n) => { prev.pos[n.id()] = Object.assign({}, n.position()); });
          // the grouping the old picture used
          const m = model(), was = state.lastMode;
          if (m && was && was !== "none") prev.groupOf = m.groupOf[was];
        }
        if (state.cy) { state.cy.destroy(); state.cy = null; }
        state.focus = null;
        filter.value = "";
        state.lastMode = groupMode();
        scopeChip.style.display = state.scope ? "inline-flex" : "none";
        if (state.scope) {
          scopeChip.querySelector(".ft-scope-name").innerHTML =
            `Neighbourhood of <code>${esc(state.scope.replace(/^(file|[fxgp]):/, ""))}</code>`;
          scopeChip.querySelector(".ft-scope-depth b").textContent = state.scopeDepth;
        }
        const elements = buildElements(data);
        const cy = cytoscape({
          container: graph, elements, style: STYLE,
          minZoom: 0.05, maxZoom: 4, boxSelectionEnabled: false, autoungrabify: false
        });
        state.cy = cy;
        if (state.showHubEdges) cy.edges(".hub").addClass("show");
        // cytoscape appends its own canvas container; keep overlays on top
        graph.append(overlay, tip, legend, zoomBox, hint);
        bindEvents();
        syncColourSel();
        syncGroupSel();
        applyColours();
        renderOverview();
        runLayout(prev, (start) => {
          const target = opts.zoomTo ? viewForId(opts.zoomTo) : readableTarget();
          transition(start, prev && prev.view, target, () => {
            if (cy !== state.cy) return;
            if (target.clipped && !prev) flash("Zoomed in to keep labels readable. Press ⤢ to see the whole graph.");
            if (focusId) select(focusId, !opts.zoomTo && cy.nodes().length > 60);
          });
        }, !opts.fresh);
      }

      function bindEvents() {
        const cy = state.cy;
        cy.on("tap", "node", (e) => select(e.target.id()));
        cy.on("tap", (e) => { if (e.target === cy) select(null); });
        cy.on("dbltap", "node", (e) => {
          const n = e.target, k = n.data("kind");
          if (k === "fn" || k === "file") setScope(n.id());
          else if (k === "grp") toggleGroup(n.id());
          else if (k === "dep") toggleDep(n.data("pkg"));
        });
        cy.on("mouseover", "node", (e) => showTip(e.target));
        cy.on("mouseover", "edge.agg", (e) => showEdgeTip(e.target));
        cy.on("mouseover", "edge.fw", (e) => showFileEdgeTip(e.target));
        cy.on("mouseout", "node, edge", () => { tip.style.display = "none"; });
        cy.on("pan zoom", () => { tip.style.display = "none"; });
      }

      function placeTip(p, above) {
        tip.style.display = "block";
        const gw = graph.clientWidth;
        tip.style.left = Math.min(gw - tip.offsetWidth - 8, Math.max(8, p.x + 12)) + "px";
        tip.style.top = Math.max(8, p.y - above - tip.offsetHeight - 6) + "px";
      }

      function showTip(node) {
        const d = node.data();
        const data = state.cache[state.current];
        const m = model();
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
            (m.hubs.has(d.name) ? `<div class="ft-muted">helper hub: select it to see its callers</div>` : "") +
            (f.unused === true ? `<div class="ft-warn-text">unused: nothing reaches it</div>` : "");
        } else if (d.kind === "ext") {
          html = `<b>${esc(d.pkg)}::${esc(d.name)}</b>`;
        } else if (d.kind === "file") {
          const n = fileNode(d.name) || {};
          html = `<b>R/${esc(d.name)}</b><div class="ft-muted">${plural(n.n_functions || 0, "function")} · ` +
            `${plural(n.loc || 0, "line")}` + (isNA(n.mean_complexity) ? "" : ` · mean complexity ${n.mean_complexity}`) + `</div>`;
        } else if (d.kind === "pkg") {
          html = `<b>${esc(d.pkg)}</b><div class="ft-muted">dependency</div>`;
        } else if (d.kind === "grp") {
          const g = m.groupById[d.gid];
          html = `<b>${esc(g.kind === "file" ? g.title : g.label)}</b>` +
            `<div class="ft-muted">${plural(g.members.length, "function")} · ${g.nExported} exported · ${plural(g.loc, "line")}</div>` +
            `<div class="ft-muted">double-click to ${node.isParent() ? "close" : "open"}</div>`;
        } else {
          const dep = findDep(d.pkg);
          html = `<b>${esc(d.pkg)}</b><div class="ft-muted">dependency · ${plural(arr(dep && dep.functions).length, "function")} used</div>` +
            `<div class="ft-muted">double-click to ${node.isParent() ? "show as one box" : "show its functions"}</div>`;
        }
        tip.innerHTML = html;
        placeTip(node.renderedPosition(), node.isParent() ? 0 : node.renderedOuterHeight() / 2);
      }

      function showEdgeTip(edge) {
        const name = (n) => esc(n.data("kind") === "fn" ? n.data("name") : n.data("pkg") ||
          (model().groupById[n.id()] || {}).label || n.id());
        const n = edge.data("n");
        const what = edge.hasClass("dispatch") ? plural(n, "dispatch link") : plural(n, "call");
        tip.innerHTML = `<b>${what}</b><div class="ft-muted">${name(edge.source())} → ${name(edge.target())}</div>`;
        placeTip(edge.renderedMidpoint(), 0);
      }

      // an arrow between two files
      function showFileEdgeTip(edge) {
        const d = edge.data();
        const what = d.type === "dispatch" ? "dispatch link" : "call site";
        tip.innerHTML = `<b>${esc(edge.source().data("label"))} → ${esc(edge.target().data("label"))}</b>` +
          `<div class="ft-muted">${plural(d.weight || 0, what)}` +
          (d.type === "dispatch" ? "" : ` · ${plural(d.pairs || 0, "function pair")}`) + `</div>`;
        placeTip(edge.renderedMidpoint(), 0);
      }

      function fileNode(name) {
        const data = state.cache[state.current];
        return data && data.files ? arr(data.files.nodes).find((n) => n.name === name) : null;
      }

      function clearHighlight() {
        const cy = state.cy;
        if (!cy) return;
        cy.elements().removeClass("faded out in focus match");
        if (!state.showHubEdges) cy.edges(".hub.show").removeClass("show");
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
        if (node.isParent()) {
          // an open group or dependency: everything in it and what it touches
          const kids = node.children();
          const es = kids.connectedEdges();
          // quiet arrows (into hubs and dependencies) stay hidden for a
          // whole group: they would cover the picture
          const loud = es.not(".hub").union(es.filter(".show"));
          loud.filter((e) => !e.source().parent().same(node)).addClass("in");
          loud.filter((e) => !e.target().parent().same(node)).addClass("out");
          keep = node.union(kids).union(loud).union(loud.connectedNodes());
        } else {
          const outE = node.outgoers("edge"), inE = node.incomers("edge");
          outE.addClass("out");
          inE.addClass("in");
          // a function shows its quiet arrows too; a closed group does not
          if (d.kind !== "grp") outE.union(inE).filter(".hub").addClass("show");
          const vis = outE.union(inE).filter((e) => !e.hasClass("hub") || e.hasClass("show"));
          keep = node.union(vis).union(vis.connectedNodes());
        }
        keep = keep.union(keep.nodes().parents());
        node.addClass("focus");
        cy.elements().not(keep).addClass("faded");
        if (center) cy.animate({ center: { eles: node }, zoom: Math.max(cy.zoom(), 0.9) },
                               { duration: 250 });
        if (d.kind === "fn") renderFunction(d.name);
        else if (d.kind === "ext") renderExternal(d.pkg, d.name);
        else if (d.kind === "file") renderFile(d.name);
        else if (d.kind === "grp") renderGroup(d.gid);
        else renderDep(d.pkg);
        if (shiny() && (d.kind === "fn" || d.kind === "ext")) {
          Shiny.setInputValue(el.id + "_function",
            { package: d.kind === "ext" ? d.pkg : state.current, name: d.name, external: d.kind === "ext" },
            { priority: "event" });
        }
      }

      // jump to a function (from the panel or the search), opening the
      // group or dependency that hides it
      function goTo(id) {
        const cy = state.cy;
        if (cy && !cy.getElementById(id).empty()) return select(id, true);
        const data = state.cache[state.current];
        const want = id.startsWith("file:") ? "files" : id.startsWith("f:") ? "functions" : null;
        if (data && want && currentView(data) !== want &&
            (want === "files" ? hasFiles(data) : hasFunctions(data))) {
          return setView(want, id);
        }
        if (cy && !state.scope && (id.startsWith("f:") || (id.startsWith("x:") && state.showDeps))) {
          const before = { expanded: new Set(state.expanded), depsOpen: new Set(state.depsOpen) };
          if (openGroupOf(id)) {
            state.history.push(Object.assign({ view: state.view, scope: null, scopeDepth: state.scopeDepth, focus: state.focus }, before));
            syncBack();
            draw(id, { animate: true, zoomTo: id });
            return;
          }
        }
        clearHighlight();
        state.focus = id;
        if (id.startsWith("f:")) renderFunction(id.slice(2));
        else if (id.startsWith("x:")) {
          const [pkg, name] = id.slice(2).split("::");
          renderExternal(pkg, name);
        } else if (id.startsWith("p:")) renderDep(id.slice(2));
        else if (id.startsWith("file:")) renderFile(id.slice(5));
        else if (id.startsWith("g:")) renderGroup(id);
      }

      // function names matching the "Find function" box, best first
      function findNames(q) {
        const names = Object.keys(state.cache[state.current].functions);
        const rank = (n) => { const l = n.toLowerCase(); return l === q ? 0 : l.startsWith(q) ? 1 : 2; };
        return names.filter((n) => n.toLowerCase().includes(q))
          .sort((a, b) => rank(a) - rank(b) || a.length - b.length || a.localeCompare(b));
      }

      function applyFilter() {
        const cy = state.cy;
        if (!cy) return;
        const q = filter.value.trim().toLowerCase();
        cy.elements().removeClass("match faded");
        if (!q) { if (state.focus) select(state.focus); return; }
        const m = model();
        const hit = (s) => String(s).toLowerCase().includes(q);
        // closed groups and dependencies light up when they hold a match
        const hits = cy.nodes().filter((n) => {
          const k = n.data("kind");
          if (k === "fn" || k === "ext" || k === "file" || k === "pkg") return hit(n.data("name"));
          if (n.isParent()) return false;
          if (k === "grp") return m.groupById[n.id()].members.some(hit);
          if (k === "dep") return arr((findDep(n.data("pkg")) || {}).functions).some((g) => hit(g.name));
          return false;
        });
        cy.elements().not(hits.union(hits.parents())).addClass("faded");
        hits.addClass("match");
        return hits;
      }
      filter.addEventListener("input", debounce(applyFilter, 120));
      filter.addEventListener("keydown", (e) => {
        if (e.key !== "Enter") return;
        const q = filter.value.trim().toLowerCase();
        if (!q || !state.cy) return;
        const best = currentView(state.cache[state.current]) === "files" ? null : findNames(q)[0];
        if (best) { filter.blur(); goTo(fnId(best)); return; }
        const hits = applyFilter();
        if (hits && hits.length) select(hits[0].id(), true);
      });

      function setView(view, focusId) {
        pushHistory();
        state.view = view;
        state.scope = null;
        state.dir = null;
        if (focusId) openGroupOf(focusId);
        draw(focusId, { fresh: true });
      }
      viewSel.addEventListener("change", () => setView(viewSel.value));
      layoutSel.addEventListener("change", () => {
        state.layout = layoutSel.value;
        state.dir = null;
        draw(state.focus, { animate: true, fresh: true });
      });
      groupSel.addEventListener("change", () => {
        pushHistory();
        state.groupBy = groupSel.value;
        state.expanded = new Set();
        state.scope = null;
        state.dir = null;
        draw(state.focus && state.focus.startsWith("f:") ? state.focus : null, { animate: true, fresh: true });
      });
      colourSel.addEventListener("change", () => { state.colourBy = colourSel.value; applyColours(); });
      root.addEventListener("keydown", (e) => {
        if (e.target.tagName === "INPUT" || e.target.tagName === "SELECT") return;
        if (e.key === "Escape" && state.scope) setScope(null);
        else if (e.key === "Backspace" && state.history.length) { e.preventDefault(); goBack(); }
      });
      depsBox.addEventListener("change", () => {
        state.showDeps = depsBox.checked;
        draw(state.focus, { animate: true });
      });
      isoBox.addEventListener("change", () => {
        state.hideIsolated = isoBox.checked;
        draw(state.focus, { animate: true });
      });
      hubBox.addEventListener("change", () => {
        state.showHubEdges = hubBox.checked;
        if (state.cy) {
          state.cy.edges(".hub").toggleClass("show", state.showHubEdges);
          if (state.focus) select(state.focus);
        }
        renderLegend();
      });
      expandAllBtn.addEventListener("click", () => {
        const m = model(), mode = groupMode();
        viewMenu.open = false;
        pushHistory();
        if (mode !== "none") m.groups[mode].forEach((g) => state.expanded.add(g.id));
        arr(state.cache[state.current].deps).forEach((d) => state.depsOpen.add(d.package));
        draw(null, { animate: true });
      });
      collapseAllBtn.addEventListener("click", () => {
        viewMenu.open = false;
        pushHistory();
        state.expanded = new Set();
        state.depsOpen = new Set();
        draw(null, { animate: true });
      });
      document.addEventListener("click", (e) => { if (!viewMenu.contains(e.target)) viewMenu.open = false; });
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
        panel.querySelectorAll("[data-toggle-group]").forEach((b) =>
          b.addEventListener("click", () => toggleGroup(b.getAttribute("data-toggle-group"))));
        panel.querySelectorAll("[data-toggle-dep]").forEach((b) =>
          b.addEventListener("click", () => toggleDep(b.getAttribute("data-toggle-dep"))));
      }
      // "pkg / file.R /" above a function's name
      function crumb(name) {
        const mode = groupMode(), m = model();
        const g = mode !== "none" && name ? m.groupOf[mode][name] : null;
        return `<div class="ft-crumb"><a href="#" data-overview>${esc(state.current)}</a> / ` +
          (g ? `<a href="#" data-go="${esc(g)}">${esc(m.groupById[g].label)}</a> / ` : "") + `</div>`;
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
          (currentView(data) === "files" ? "" : structureHtml()) +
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

      // how the graph is grouped, and which helpers are hubs
      function structureHtml() {
        const m = model(), mode = groupMode();
        let html = "";
        if (mode !== "none") {
          const gs = m.groups[mode];
          html += `<div class="ft-small ft-structure">Grouped by ${mode === "file" ? "source file" : "call-graph cluster"}: ` +
            `${plural(gs.length, mode === "file" ? "file" : "cluster")}, ${state.expanded.size} open. ` +
            `Double-click a box to open it, or press Enter in <i>Find function</i> to jump to one.</div>`;
        }
        if (m.hubs.size && !state.scope) {
          const hs = [...m.hubs].sort((a, b) => m.callers[b] - m.callers[a]);
          html += h4(`Helper hubs <span class="ft-muted" title="Called by ${m.hubMin} or more functions">${hs.length}</span>`) +
            `<div class="ft-muted ft-small">Called from all over the package, so arrows into them are drawn only for the selected function${state.showHubEdges ? "" : " (<i>View</i> menu to show all)"}.</div>` +
            fnTable(hs.map((n) => ({ name: n })), (f) => m.callers[f.name] + "×");
        }
        return html;
      }

      // a file or cluster: what is in it and what it talks to
      function renderGroup(gid) {
        const m = model(), data = state.cache[state.current];
        const g = m.groupById[gid];
        if (!g) return renderOverview();
        const fs = g.members.map((nm) => data.functions[nm]).filter(Boolean);
        const inside = new Set(g.members);
        const groupOf = m.groupOf[g.kind];
        const out = {}, inn = {};
        fs.forEach((f) => {
          arr(f.calls).forEach((c) => {
            if (m.have.has(c) && !inside.has(c)) out[groupOf[c]] = (out[groupOf[c]] || 0) + 1;
          });
          arr(f.callers).forEach((c) => {
            if (m.have.has(c) && !inside.has(c)) inn[groupOf[c]] = (inn[groupOf[c]] || 0) + 1;
          });
        });
        const rows = (o, empty) => Object.keys(o).length
          ? `<table class="ft-table">${Object.keys(o).sort((a, b) => o[b] - o[a]).map((k) =>
            `<tr><td><a href="#" class="ft-link" data-go="${esc(k)}">${esc(m.groupById[k].label)}</a></td>` +
            `<td class="ft-num">${plural(o[k], "call")}</td></tr>`).join("")}</table>`
          : `<div class="ft-muted">${empty}</div>`;
        const reached = fs.filter((f) => f.tested === "direct" || f.tested === "indirect").length;
        const hasTests = fs.some((f) => !isNA(f.tested));
        const cx = fs.map((f) => f.complexity).filter((x) => !isNA(x));
        const nUnused = fs.filter((f) => f.unused === true).length;
        const isOpen = state.expanded.has(gid);
        const sorted = fs.slice().sort((a, b) => (m.callers[b.name] - m.callers[a.name]) || (b.loc - a.loc));
        setPanel(
          `<div class="ft-crumb"><a href="#" data-overview>${esc(state.current)}</a> /</div>` +
          `<div class="ft-kicker">${g.kind === "file" ? "Source file" : "Cluster of functions that call one another"}</div>` +
          `<div class="ft-h3 ft-fn" role="heading" aria-level="3">${esc(g.kind === "file" ? g.title : g.label)}</div>` +
          (groupMode() === g.kind && !state.scope
            ? `<div class="ft-actions"><button type="button" class="ft-btn" data-toggle-group="${esc(gid)}">` +
              `${isOpen ? "Close" : "Open"} this ${g.kind}</button> <span class="ft-muted ft-small">or double-click it</span></div>` : "") +
          `<div class="ft-stats">${stat("functions", fs.length)}${stat("exported", g.nExported)}${stat("lines of code", g.loc)}` +
          (cx.length ? stat("max complexity", Math.max(...cx)) : "") +
          (hasTests ? stat("tested", `${reached}/${fs.length}`) : "") +
          (nUnused ? stat("unused", nUnused) : "") + `</div>` +
          h4(`<span class="ft-dot ft-dot-out"></span>Calls into`) + rows(out, "No other group.") +
          h4(`<span class="ft-dot ft-dot-in"></span>Called from`) + rows(inn, "No other group.") +
          h4(`Functions <span class="ft-muted">most called first</span>`) +
          fnTable(sorted, (f) => `${m.callers[f.name]}× · ${plural(+f.loc || 0, "line")}`)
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
          crumb(name) +
          `<div class="ft-h3 ft-fn" role="heading" aria-level="3">${esc(name)}</div>` +
          `<div class="ft-badges">` +
          (f.exported ? tag("exported", "ft-tag-exp") : tag("internal")) + kindTag + madeBy +
          (arr(f.callers).includes(name) ? tag("recursive") : "") +
          (model().hubs.has(name) ? tag("helper hub", "ft-tag-hub",
            `Called by ${model().callers[name]} functions. Arrows into it show only when it or a caller is selected.`) : "") +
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
          (state.showDeps && !state.scope && currentView(state.cache[state.current]) !== "files"
            ? `<div class="ft-actions"><button type="button" class="ft-btn" data-toggle-dep="${esc(pkg)}">` +
            `${state.depsOpen.has(pkg) ? "Show as one box" : "Show its functions"}</button>` +
            ` <span class="ft-muted ft-small">or double-click it</span></div>` : "") +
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
          state.groupBy = ["auto", "file", "cluster", "none"].includes(o.group) ? o.group : "auto";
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
        getCy: () => state.cy,
        // for benchmarks and tests: how long the last layout took
        stats: () => ({ layoutMs: state.layoutMs, groupMode: groupMode(), hubs: [...(model() || { hubs: [] }).hubs] })
      };
      if (el.id) registry[el.id] = instance;
      return instance;
    }
  });
})();
