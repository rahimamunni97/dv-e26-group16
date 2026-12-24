// =====================================================================
// Graph 12 - Student flow: a hand-made D3.js (v7) visualization
//
// Four stages: tuition fees -> semester 1 result -> semester 2 result
// -> final outcome. Each band is split by final outcome and coloured by
// it, so you can see where the dropout stream forms. Moving dots are a
// sample of real students travelling their own path.
//
// The layout (node stacking, band ordering, curved ribbons, particles)
// is written from scratch here; no Sankey library is used.
// Data arrives from Shiny via session$sendCustomMessage("flow_data").
// =====================================================================
(function () {
  const STAGES = [
    { key: "f",  title: "Tuition fees",  order: ["Fees paid", "Fees not paid"] },
    { key: "s1", title: "Semester 1",    order: ["All units passed", "Some units passed", "No unit passed"] },
    { key: "s2", title: "Semester 2",    order: ["All units passed", "Some units passed", "No unit passed"] },
    { key: "o",  title: "Final outcome", order: ["Graduate", "Enrolled", "Dropout"] }
  ];
  const OUTCOMES = ["Graduate", "Enrolled", "Dropout"];
  const COLOR = { Dropout: "#D55E00", Enrolled: "#E69F00", Graduate: "#0072B2" };
  const MAX_DOTS = 400;
  const reduceMotion = window.matchMedia &&
    window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  let rows = [];
  let timer = null;

  function toRows(msg) {
    const r = msg.rows;
    if (Array.isArray(r)) return r;               // row-wise JSON
    const n = r.o ? r.o.length : 0;               // column-wise JSON
    const out = [];
    for (let i = 0; i < n; i++) out.push({ f: r.f[i], s1: r.s1[i], s2: r.s2[i], o: r.o[i] });
    return out;
  }

  const pct = d3.format(".0%");
  const fmt = d3.format(",");

  function draw() {
    const el = document.getElementById("student-flow");
    if (!el) return;
    const width = el.clientWidth;
    if (width < 50) return;                        // tab hidden: wait for resize
    if (timer) { timer.stop(); timer = null; }
    el.innerHTML = "";

    const height = 540;
    const m = { top: 62, right: 130, bottom: 16, left: 130 };
    const nodeW = 14;
    const gapFrac = 0.04;                          // vertical gap between boxes

    const tip = d3.select(el).append("div").attr("class", "flow-tip").style("opacity", 0);
    const svg = d3.select(el).append("svg")
      .attr("width", width).attr("height", height)
      .attr("role", "img")
      .attr("aria-label", "Flow of students from tuition fees through semesters to final outcome");

    const total = rows.length;
    if (total === 0) {
      svg.append("text").attr("x", width / 2).attr("y", height / 2)
        .attr("text-anchor", "middle").attr("fill", "#555")
        .text("No students match the filters.");
      return;
    }

    const innerH = height - m.top - m.bottom;
    const x = d3.scalePoint().domain(d3.range(STAGES.length))
      .range([m.left, width - m.right]);

    // ---- nodes: one box per category per stage, stacked top to bottom
    const nodes = [];
    const nodeIndex = {};
    STAGES.forEach((st, si) => {
      const counts = d3.rollup(rows, v => v.length, d => d[st.key]);
      const present = st.order.filter(k => counts.get(k));
      const gap = innerH * gapFrac;
      const usable = innerH - gap * (present.length - 1);
      let y = m.top;
      present.forEach(k => {
        const n = counts.get(k);
        const h = usable * n / total;
        const drop = rows.filter(d => d[st.key] === k && d.o === "Dropout").length / n;
        const node = { stage: si, name: k, n, y0: y, y1: y + h, outY: y, inY: y, drop };
        nodes.push(node);
        nodeIndex[si + "|" + k] = node;
        y += h + gap;
      });
    });
    const scaleH = nodes[0] ? (nodes[0].y1 - nodes[0].y0) / nodes[0].n : 1;

    // ---- links: (stage i category, stage i+1 category, final outcome)
    const links = [];
    for (let si = 0; si < STAGES.length - 1; si++) {
      const a = STAGES[si].key, b = STAGES[si + 1].key;
      const roll = d3.rollup(rows, v => v.length, d => d[a], d => d[b], d => d.o);
      STAGES[si].order.forEach(ka => {
        STAGES[si + 1].order.forEach(kb => {
          OUTCOMES.forEach(o => {
            const n = roll.get(ka)?.get(kb)?.get(o);
            if (n) links.push({ si, src: nodeIndex[si + "|" + ka], tgt: nodeIndex[(si + 1) + "|" + kb], o, n });
          });
        });
      });
    }
    // stack at the source side in (target, outcome) order, at the target side in (source, outcome) order
    const ordIdx = (si, k) => STAGES[si].order.indexOf(k);
    links.slice().sort((p, q) => p.si - q.si || p.src.y0 - q.src.y0 ||
        ordIdx(p.si + 1, p.tgt.name) - ordIdx(q.si + 1, q.tgt.name) || OUTCOMES.indexOf(p.o) - OUTCOMES.indexOf(q.o))
      .forEach(l => { const h = l.n * scaleH; l.ys0 = l.src.outY; l.ys1 = l.src.outY + h; l.src.outY += h; });
    links.slice().sort((p, q) => p.si - q.si || p.tgt.y0 - q.tgt.y0 ||
        ordIdx(p.si, p.src.name) - ordIdx(q.si, q.src.name) || OUTCOMES.indexOf(p.o) - OUTCOMES.indexOf(q.o))
      .forEach(l => { const h = l.n * scaleH; l.yt0 = l.tgt.inY; l.yt1 = l.tgt.inY + h; l.tgt.inY += h; });

    const xs = l => x(l.si) + nodeW / 2;
    const xt = l => x(l.si + 1) - nodeW / 2;
    function ribbon(l) {
      const x0 = xs(l), x1 = xt(l), xm = (x0 + x1) / 2;
      return `M${x0},${l.ys0} C${xm},${l.ys0} ${xm},${l.yt0} ${x1},${l.yt0}` +
             `L${x1},${l.yt1} C${xm},${l.yt1} ${xm},${l.ys1} ${x0},${l.ys1}Z`;
    }

    // ---- stage titles
    svg.append("g").selectAll("text").data(STAGES).join("text")
      .attr("x", (d, i) => x(i)).attr("y", 18).attr("text-anchor", "middle")
      .attr("class", "flow-stage").text(d => d.title);

    // ---- ribbons
    const linkG = svg.append("g");
    const linkSel = linkG.selectAll("path").data(links).join("path")
      .attr("d", ribbon).attr("fill", d => COLOR[d.o]).attr("fill-opacity", 0.35)
      .on("mousemove", (ev, d) => {
        d3.select(ev.currentTarget).attr("fill-opacity", 0.7);
        showTip(ev, `<b>${d.src.name} → ${d.tgt.name}</b><br>` +
          `Final outcome: ${d.o}<br>${fmt(d.n)} students (${pct(d.n / d.src.n)} of "${d.src.name}")`);
      })
      .on("mouseleave", ev => { d3.select(ev.currentTarget).attr("fill-opacity", 0.35); hideTip(); });

    // ---- particles (drawn under the boxes, over the ribbons)
    const dotG = svg.append("g").attr("pointer-events", "none");

    // ---- nodes
    const nodeG = svg.append("g").selectAll("g").data(nodes).join("g");
    nodeG.append("rect")
      .attr("x", d => x(d.stage) - nodeW / 2).attr("y", d => d.y0)
      .attr("width", nodeW).attr("height", d => Math.max(1, d.y1 - d.y0))
      .attr("rx", 3).attr("fill", d => d.stage === 3 ? COLOR[d.name] : "#3b4652")
      .on("mousemove", (ev, d) => {
        linkSel.attr("fill-opacity", l => (l.src === d || l.tgt === d) ? 0.7 : 0.12);
        showTip(ev, `<b>${STAGES[d.stage].title}: ${d.name}</b><br>${fmt(d.n)} students (${pct(d.n / total)})` +
          (d.stage < 3 ? `<br>Dropout rate: <b>${pct(d.drop)}</b>` : ""));
      })
      .on("mouseleave", () => { linkSel.attr("fill-opacity", 0.35); hideTip(); });
    nodeG.append("text")
      .attr("class", "flow-label")
      .attr("x", d => d.stage === 0 ? x(0) - nodeW : d.stage === 3 ? x(3) + nodeW : x(d.stage))
      .attr("y", d => (d.stage === 1 || d.stage === 2) ? d.y0 - 5 : (d.y0 + d.y1) / 2)
      .attr("dy", d => (d.stage === 1 || d.stage === 2) ? 0 : "0.35em")
      .attr("text-anchor", d => d.stage === 0 ? "end" : d.stage === 3 ? "start" : "middle")
      .text(d => (d.y1 - d.y0) > 6 || d.stage === 0 || d.stage === 3 ? `${d.name} · ${fmt(d.n)}` : "");

    function showTip(ev, html) {
      const r = el.getBoundingClientRect();
      tip.html(html).style("opacity", 1)
        .style("left", (ev.clientX - r.left + 14) + "px")
        .style("top", (ev.clientY - r.top + 10) + "px");
    }
    function hideTip() { tip.style("opacity", 0); }

    // ---- moving dots: a sample of students, each following its own path
    const box = document.getElementById("flow-dots");
    const wantDots = box ? box.checked : true;
    if (!wantDots || reduceMotion) return;

    const sample = d3.shuffle(rows.slice()).slice(0, Math.min(MAX_DOTS, rows.length));
    const linkFor = {};
    links.forEach(l => { linkFor[l.si + "|" + l.src.name + "|" + l.tgt.name + "|" + l.o] = l; });
    const dots = sample.map(d => {
      const segs = [];
      for (let si = 0; si < 3; si++) {
        segs.push(linkFor[si + "|" + d[STAGES[si].key] + "|" + d[STAGES[si + 1].key] + "|" + d.o]);
      }
      return { segs, o: d.o, f: Math.random(), phase: Math.random() * 3, speed: 0.6 + Math.random() * 0.5 };
    });
    const circles = dotG.selectAll("circle").data(dots).join("circle")
      .attr("r", 2.2).attr("fill", d => COLOR[d.o]).attr("stroke", "white").attr("stroke-width", 0.5);

    function pos(d, u) {                     // u in [0, 3): which band and how far along
      const k = Math.min(2, Math.floor(u)), t = u - k, l = d.segs[k];
      const x0 = xs(l), x1 = xt(l);
      const y0 = l.ys0 + d.f * (l.ys1 - l.ys0), y1 = l.yt0 + d.f * (l.yt1 - l.yt0);
      // the same cubic Bezier as the ribbon edge (control points at the middle x)
      const xm = (x0 + x1) / 2, it = 1 - t;
      const px = it * it * it * x0 + 3 * it * t * xm + t * t * t * x1;
      const py = y0 + (y1 - y0) * t * t * (3 - 2 * t);
      return [px, py];
    }
    timer = d3.timer(elapsed => {
      const s = elapsed / 4000;              // about 4 seconds per band
      circles.each(function (d) {
        const u = (d.phase + s * d.speed) % 3;
        const p = pos(d, u);
        this.setAttribute("cx", p[0]); this.setAttribute("cy", p[1]);
      });
    });
  }

  // Redraw when data arrives, when the card resizes (tab shown, full screen) or the toggle changes
  if (window.Shiny) {
    Shiny.addCustomMessageHandler("flow_data", msg => { rows = toRows(msg); draw(); });
  } else {
    document.addEventListener("DOMContentLoaded", () =>
      Shiny.addCustomMessageHandler("flow_data", msg => { rows = toRows(msg); draw(); }));
  }
  let lastW = 0;
  const ro = new ResizeObserver(entries => {
    const w = entries[0].contentRect.width;
    if (Math.abs(w - lastW) > 4) { lastW = w; draw(); }
  });
  document.addEventListener("DOMContentLoaded", () => {
    const el = document.getElementById("student-flow");
    if (el) ro.observe(el);
    const box = document.getElementById("flow-dots");
    if (box) box.addEventListener("change", draw);
  });
})();
