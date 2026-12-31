// Hi-contrast colours for the atlas panels (research/atlas.html, research/atlas-cities.html).
// The fused scheme colours a bloc by its vote and makeup, so places compare; but blocs within one place can look
// alike. The "Hi-contrast" button beside each place's name switches every panel to ColorBrewer Set3 (with darker
// twins past 12 blocs), assigned so blocs that touch on the map or sit close in the PCA get the most different
// colours. Swaps the bloc swatches, the map (and its zoom image), the rotating PCA and the grouped heatmap's bloc bar.
// Colours: files/atlas/set3_colors.json; images: files/images/research/atlas-set3/ (Local Politics project,
// code/atlas/set3/). A panel whose bloc list no longer matches the JSON (republished on a new fit since) gets no
// button, so it can never show colours for the wrong blocs. The choice holds while moving between places in a visit.
(() => {
  const SRC = document.currentScript ? document.currentScript.src : location.href;
  const JSON_URL = new URL("set3_colors.json", SRC).href;
  const IMG = /atlas-(fused|set3)\/([a-z_0-9]+)_(map\.png|map_hi\.png|pca\.gif)$/;
  const ink = hex => {
    const c = [1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16) / 255);
    return c.reduce((s, x, i) => s + [0.2126, 0.7152, 0.0722][i] * Math.pow(x, 2.2), 0) > 0.32 ? "#111" : "#fff";
  };
  let on = false; try { on = sessionStorage.getItem("atlas-hc") === "1"; } catch (e) {}

  const css = document.createElement("style");
  css.textContent = ".atlas-panel-head .atlas-hc-wrap { margin-left: auto; margin-right: .75rem; align-self: center; }" +
    ".atlas-hc { font: inherit; font-size: .8rem; padding: .3rem .75rem; border: 1px solid #bbb; border-radius: 999px; color: #333;" +
    " background: #fff; cursor: pointer; transition: border-color .15s, background .15s; }" +
    ".atlas-hc:hover, .atlas-hc:focus-visible { border-color: #222; background: #f4f3ef; }" +
    ".atlas-hc[aria-pressed=true] { background: #222; border-color: #222; color: #fff; }";
  document.head.appendChild(css);

  const swapSrc = (s, hc) => s && s.replace(IMG, (m, _, k, f) => `atlas-${hc ? "set3" : "fused"}/${k}_${f}`);

  function apply(panel, cols, hc) {
    panel.querySelectorAll(".atlas-blocs .bloc-swatch").forEach(sw => {
      if (sw.dataset.fused == null) sw.dataset.fused = sw.getAttribute("style") || "";
      const c = cols[sw.textContent.trim()];
      sw.setAttribute("style", hc && c ? `background:${c};color:${ink(c)}` : sw.dataset.fused);
    });
    panel.querySelectorAll("img").forEach(img => {
      const s = img.getAttribute("src"), hi = img.dataset.hi;
      if (s && IMG.test(s)) img.setAttribute("src", swapSrc(s, hc));
      if (hi && IMG.test(hi)) img.dataset.hi = swapSrc(hi, hc);
    });
    panel._hc = hc ? cols : null;                       // read by atlas_heatmap.js
    panel.dispatchEvent(new Event("atlas-recolor"));
    const btn = panel.querySelector(".atlas-hc");
    if (btn) btn.setAttribute("aria-pressed", String(hc));
  }

  document.addEventListener("DOMContentLoaded", () => {
    fetch(JSON_URL).then(r => { if (!r.ok) throw r.status; return r.json(); }).then(J => {
      const ready = [];
      document.querySelectorAll(".atlas-panel").forEach(panel => {
        const key = panel.id.replace(/^panel-/, ""), d = J[key], head = panel.querySelector(".atlas-panel-head");
        if (!d || !head) return;
        // the panel's blocs (number and unit count) must be the ones the Set3 images were drawn for
        const lis = [...panel.querySelectorAll(".atlas-blocs li")];
        const same = lis.length === Object.keys(d.n).length && lis.every(li => {
          const b = li.querySelector(".bloc-swatch").textContent.trim(), m = li.querySelector(".bloc-meta");
          const n = m && m.textContent.match(/^[\d,]+/);
          return d.n[b] != null && n && +n[0].replace(/,/g, "") === d.n[b];
        });
        if (!same) return;
        const wrap = document.createElement("span"); wrap.className = "atlas-hc-wrap";
        wrap.innerHTML = '<button type="button" class="atlas-hc" aria-pressed="false" title="Switch between the shared national colors and distinct colors for this place&rsquo;s blocs">Hi-contrast</button>';
        head.querySelector(".atlas-close").before(wrap);
        wrap.firstChild.addEventListener("click", () => {
          on = !on;
          try { on ? sessionStorage.setItem("atlas-hc", "1") : sessionStorage.removeItem("atlas-hc"); } catch (e) {}
          ready.forEach(([p, c]) => apply(p, c, on));
        });
        ready.push([panel, d.c]);
      });
      if (on) ready.forEach(([p, c]) => apply(p, c, true));
    }).catch(() => {});                                   // no colours: the panels keep the fused scheme, no buttons
  });
})();
