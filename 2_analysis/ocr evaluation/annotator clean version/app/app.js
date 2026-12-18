(() => {
  "use strict";

  const M = window.MANIFEST;
  const COLS = M.columns;          // all columns of annuaire_clean.csv + clean_row (always saved)
  const GROUPS = M.groups;         // [{name, cols, default}] — controls display only
  const RAW_COLS = M.raw_columns;  // columns of the raw LLM output, shown for reference only
  const FLAGS = new Set(M.flags);  // TRUE/FALSE variables, edited by clicking
  const READONLY = new Set(M.readonly);
  const PAGES = M.pages;
  const CSV_HEAD = ["page", "row_source", ...COLS, "annotator", "opened_at", "saved_at"];
  const PAGE_CONST = ["file", "year", "Page", "file_page_number", "year_annuaire", "dep_num"];
  const $ = id => document.getElementById(id);
  const WIDTH = { prix_abonnement1: "num", prix_abonnement2: "num", prix_numero: "num", periodnum: "num",
                  prix_ann: "num", prix_recl: "num", tirage: "num", fondation: "num",
                  clean_row: "num", file_row_id: "num", year: "num", Page: "num",
                  prix_abonnement1: "num", prix_abonnement2: "num", prix_numero: "num", departement: "",
                  file_page_number: "num", year_annuaire: "num", dep_num: "num", annuaire_id_yn: "num",
                  com: "num", temp_id: "num", annuaire_id: "num",
                  titre: "wide", clean_titre: "wide", imprimeur: "wide", agence_pub: "wide",
                  file: "wide", arrondissement: "wide", description: "xwide",
                  ...Object.fromEntries(M.flags.map(c => [c, "flag"])) };
  const WEIGHT = { flag: 1.4, num: 2.4, "": 3.6, wide: 5.5, xwide: 9 };

  // which table is shown: "clean" (the one annotated) or "raw" (the LLM output, read-only).
  // Named tableView because `view` further down is the image's zoom/pan state.
  let tableView = "clean";

  // which columns are shown: one selection for all pages (saved per annotator, see setVisible).
  //
  // A saved selection is only reused when it was made against THESE columns. COLS_SIG below
  // changes whenever the columns of annuaire_clean.csv change, and a selection saved under a
  // different signature is dropped, so the defaults of the groups win. Without this, a
  // selection made before the columns were regrouped kept showing its own 37 columns and the
  // new defaults never applied.
  const COLS_SIG = `${COLS.length}:${COLS.join(",")}`;
  const defaultVisible = () => new Set(GROUPS.flatMap(g => g.default));
  let visible = defaultVisible();
  try {
    const saved = JSON.parse(localStorage.getItem("annot.rawcols"));
    if (saved && saved.sig === COLS_SIG && Array.isArray(saved.columns)) {
      const kept = new Set(saved.columns.filter(c => COLS.includes(c)));
      if (kept.size) visible = kept;
    } else if (saved) {
      localStorage.removeItem("annot.rawcols");   // made against other columns: forget it
    }
  } catch (_) { try { localStorage.removeItem("annot.rawcols"); } catch (_) {} }
  const shownCols = () => GROUPS.flatMap(g => g.cols).filter(c => visible.has(c));
  const LABEL = { ville_annuaire: "ville (page)", periodicite: "périod.", periodnum: "périod. /sem.",
                  prix_abonnement1: "ab. 1", prix_abonnement2: "ab. 2", prix_numero: "n°",
                  orientation_pol: "orient. pol.", specialite: "spécialité", redacteur: "rédacteur",
                  gerant: "gérant", agence_pub: "agence pub", prix_ann: "ann.", prix_recl: "récl.",
                  fondation: "fond.", clean_titre: "titre (clean)", ville: "ville (clean)",
                  com: "code com.", arrondissement: "arrond.", dep_num: "dépt n°",
                  year_annuaire: "year annu.", file_page_number: "page n°", annuaire_id_yn: "annu. id y/n",
                  clean_row: "clean row", departement: "dépt", prix_abonnement1: "ab. 1",
                  prix_abonnement2: "ab. 2", prix_numero: "n°" };

  let annotator = null;
  let progress = null;      // {position, pages: {stem: {status, edited, n_rows, comment, updated}}}
  let pos = 0;              // index in PAGES
  let rows = [];            // current page rows: {row_source, file_row_id, ...COLS}
  let baseline = null;      // snapshot of the page as last loaded/validated, to detect unsaved edits

  // ---------- server I/O ----------
  const api = (name) => `/api/file?annotator=${encodeURIComponent(annotator)}&name=${encodeURIComponent(name)}`;
  async function readFile(name) {
    const r = await fetch(api(name), { cache: "no-store" });
    if (r.status === 404) return null;
    if (!r.ok) throw new Error(`read ${name}: ${r.status}`);
    return (await r.text()).replace(/^﻿/, "");
  }
  async function writeFile(name, text) {
    const r = await fetch(api(name), { method: "POST", body: text, headers: { "Content-Type": "text/plain; charset=utf-8" } });
    if (!r.ok) throw new Error(`write ${name}: ${r.status}`);
  }

  // ---------- CSV ----------
  function toCSV(header, records) {
    const q = v => `"${String(v ?? "").replace(/"/g, '""')}"`;
    return [header, ...records].map(r => r.map(q).join(",")).join("\r\n") + "\r\n";
  }
  function parseCSV(text) {
    const out = []; let row = [], f = "", i = 0, inQ = false;
    while (i < text.length) {
      const c = text[i];
      if (inQ) {
        if (c === '"') { if (text[i + 1] === '"') { f += '"'; i++; } else inQ = false; }
        else f += c;
      } else if (c === '"') inQ = true;
      else if (c === ",") { row.push(f); f = ""; }
      else if (c === "\n" || c === "\r") {
        if (c === "\r" && text[i + 1] === "\n") i++;
        row.push(f); out.push(row); row = []; f = "";
      } else f += c;
      i++;
    }
    if (f !== "" || row.length) { row.push(f); out.push(row); }
    return out;
  }

  // ---------- page data ----------
  const page = () => PAGES[pos];
  const pipelineRows = p => p.rows.map(r => ({ row_source: "clean", ...Object.fromEntries(COLS.map(c => [c, r[c] ?? ""])) }));
  const rowKey = r => r.clean_row;   // "clean:<row in annuaire_clean.csv>", unique; empty for added rows
  const csvName = stem => `${stem}.csv`;

  function pageCSV() {
    const stem = page().stem, now = new Date().toISOString(), opened = pageState(stem).opened_at;
    return toCSV(CSV_HEAD, rows.map(r => [stem, r.row_source, ...COLS.map(c => r[c]), annotator, opened, now]));
  }
  const pageState = stem => progress.pages[stem] || (progress.pages[stem] = {});
  function logEvent(action) {
    (progress.log || (progress.log = [])).push({ time: new Date().toISOString(), page: page().stem, action });
  }
  function originalIndex(p) {
    return Object.fromEntries(pipelineRows(p).map(r => [rowKey(r), r]));
  }
  function isEdited() {
    const orig = page().rows;
    if (rows.length !== orig.length) return true;
    const idx = originalIndex(page());
    return rows.some(r => { const o = idx[rowKey(r)]; return !o || COLS.some(c => (o[c] ?? "") !== r[c]); });
  }

  async function loadPage(i) {
    pos = Math.max(0, Math.min(PAGES.length - 1, i));
    const p = page();
    const st = pageState(p.stem);
    if (!st.opened_at) st.opened_at = new Date().toISOString();
    logEvent("open");
    const text = await readFile(csvName(p.stem));   // exists only if the page was validated before
    if (text === null) {
      rows = pipelineRows(p);
    } else {
      const parsed = parseCSV(text);
      const head = parsed.shift() || [];
      rows = parsed.filter(r => r.some(v => v !== "")).map(r => {
        const o = Object.fromEntries(head.map((h, k) => [h, r[k] ?? ""]));
        return { row_source: o.row_source || "new", ...Object.fromEntries(COLS.map(c => [c, o[c] ?? ""])) };
      });
    }
    progress.position = pos;
    $("comment").value = (progress.pages[p.stem] || {}).comment || "";
    baseline = snapshot();
    showImage(p);
    renderMeta();
    renderTable();
    if (tableView === "raw") renderRaw();   // the raw view follows the page being shown
    saveProgress();
  }

  // ---------- saving: the page CSV is written only on Validate ----------
  const snapshot = () => JSON.stringify([rows, $("comment").value.trim()]);
  const unsaved = () => snapshot() !== baseline;
  function markDirty() {
    $("dirty").textContent = unsaved() ? "unsaved — Validate to save" : "";
  }
  async function savePage() {
    try {
      await writeFile(csvName(page().stem), pageCSV());
      baseline = snapshot();
    } catch (e) { toast("Could not save — is the annotator window still open?", true); throw e; }
  }
  async function saveProgress() {
    const recs = PAGES.map((p, k) => {
      const s = progress.pages[p.stem] || {};
      return [k + 1, p.stem, p.year, p.departement, p.page_idx, p.overlap, s.status || "", s.edited ?? "", s.n_rows ?? "", s.comment || "", s.opened_at || "", s.updated || ""];
    });
    await writeFile("_progress.json", JSON.stringify(progress, null, 1));
    await writeFile("_progress.csv", toCSV(["order", "page", "year", "departement", "page_idx", "overlap", "status", "edited", "n_rows", "comment", "opened_at", "updated"], recs));
    await writeFile("_log.csv", toCSV(["time", "annotator", "page", "action"], (progress.log || []).map(e => [e.time, annotator, e.page, e.action])));
  }
  async function setStatus(status) {
    const st = pageState(page().stem);
    if (status === "validated") {
      await savePage();
      Object.assign(st, { status, edited: isEdited(), n_rows: rows.length, comment: $("comment").value.trim(), updated: new Date().toISOString() });
    } else if (st.status !== "validated") {
      // skipping never writes the table; a validated page keeps its status and saved CSV
      Object.assign(st, { status, comment: $("comment").value.trim(), updated: new Date().toISOString() });
    }
    logEvent(status === "validated" ? "validate" : "skip");
    await saveProgress();
  }

  // ---------- navigation ----------
  async function go(delta, status) {
    try {
      if (status !== "validated" && unsaved() &&
          !confirm("This page has edits that are not validated. Discard them?")) return;
      if (status) await setStatus(status);
      if (status) toast(status === "validated" ? "Validated ✓" : "Skipped");
      if (pos + delta >= PAGES.length) return showDone();
      if (pos + delta < 0) return toast("This is the first page");
      await loadPage(pos + delta);
    } catch (e) { console.error(e); }
  }
  function showDone() {
    const c = counts();
    $("doneText").textContent = `${c.validated} validated, ${c.skipped} skipped, ${PAGES.length - c.validated - c.skipped} not seen, out of ${PAGES.length} pages.`;
    $("doneSkipped").disabled = c.validated === PAGES.length;
    $("done").classList.remove("hidden");
  }
  function firstUnfinished(includeSkipped) {
    const ok = s => s && (s.status === "validated" || (!includeSkipped && s.status === "skipped"));
    for (let k = 0; k < PAGES.length; k++) {
      const j = (pos + 1 + k) % PAGES.length;
      if (!ok(progress.pages[PAGES[j].stem])) return j;
    }
    return -1;
  }

  // ---------- rendering ----------
  function counts() {
    const v = Object.values(progress.pages);
    return { validated: v.filter(s => s.status === "validated").length, skipped: v.filter(s => s.status === "skipped").length };
  }
  function renderMeta() {
    const p = page();
    const st = (progress.pages[p.stem] || {}).status;
    $("meta").innerHTML = [
      `<span class="chip"><b>${p.year}</b></span>`,
      `<span class="chip"><b>${esc(p.departement)}</b></span>`,
      `<span class="chip" title="Page number within the département (${esc(p.stem)})">page ${p.page_idx + 1} of dept.</span>`,
      p.overlap ? `<span class="chip" title="This page is shared with the next département">overlap</span>` : "",
      `<span class="chip okc" title="Rows of annuaire_clean.csv on this page">${p.n_rows} clean row${p.n_rows === 1 ? "" : "s"}</span>`,
      st ? `<span class="chip status-${st}">${st}</span>` : "",
    ].join("");
    $("meta").title = p.stem;
    const c = counts(), n = PAGES.length;
    $("progress").innerHTML = `<span>${pos + 1} / ${n}</span>
      <span class="pbar" title="${c.validated} validated, ${c.skipped} skipped"><i class="v" style="width:${100 * c.validated / n}%"></i><i class="s" style="width:${100 * c.skipped / n}%"></i></span>
      <span>${c.validated} validated · ${c.skipped} skipped</span>`;
    $("prev").disabled = pos === 0;
  }

  const label = c => LABEL[c] || (FLAGS.has(c) ? c.replace(/_(pol|spe)$/, "") : c.replace(/_/g, " "));
  function header(cols) {
    const total = cols.reduce((s, c) => s + WEIGHT[WIDTH[c] || ""], 0);
    return `<tr><th class="fix">row</th>${cols.map(c =>
      `<th class="${WIDTH[c] || ""}" style="width:${(94 * WEIGHT[WIDTH[c] || ""] / total).toFixed(2)}%" title="${c}">${label(c)}</th>`).join("")}</tr>`;
  }

  function renderTable() {
    const idx = originalIndex(page());
    const cols = shownCols();
    $("grid").querySelector("thead").innerHTML = header(cols);
    const tb = $("grid").querySelector("tbody");
    if (!rows.length) {
      tb.innerHTML = `<tr><td colspan="${cols.length + 1}"><div class="empty">The cleaned dataset has no rows for this page. Add rows with “+ Row” if the page lists periodicals, otherwise validate as is.</div></td></tr>`;
      markDirty();
      return;
    }
    tb.innerHTML = rows.map((r, i) => {
      const o = idx[rowKey(r)];
      const cells = cols.map(c => {
        const ed = !o || (o[c] ?? "") !== r[c];
        const cls = `${ed && r[c] !== "" || (o && ed) ? "edited" : ""}${READONLY.has(c) ? " ro" : ""}`;
        if (FLAGS.has(c)) return `<td class="${cls}"><div class="c flag" data-r="${i}" data-c="${c}" title="${c}: click to change (TRUE → FALSE → empty)">${flagGlyph(r[c])}</div></td>`;
        const editable = READONLY.has(c) ? "" : `contenteditable="true" spellcheck="false"`;
        return `<td class="${cls}"><div class="c ${WIDTH[c] || ""}" ${editable} data-r="${i}" data-c="${c}">${esc(r[c])}</div></td>`;
      }).join("");
      return `<tr class="src-${r.row_source}"><td class="fix"><button class="del" data-del="${i}" title="Delete row">×</button><span class="tag ${r.row_source}">${r.row_source}</span><span class="rid">${esc(r.file_row_id)}</span></td>${cells}</tr>`;
    }).join("");
    markDirty();
  }

  const flagGlyph = v => v === "TRUE" ? `<span class="yes">✓</span>` : v === "FALSE" ? `<span class="no">✗</span>` : `<span class="na">·</span>`;

  // ---------- column chooser ----------
  function renderColumnPanel() {
    $("colPanel").innerHTML = GROUPS.map((g, gi) => `
      <div class="cgroup">
        <div class="chead"><b>${g.name}</b> <span class="muted">${g.cols.filter(c => visible.has(c)).length}/${g.cols.length}</span>
          <span class="spacer"></span>
          <button class="link" data-g="${gi}" data-set="default">default</button>
          <button class="link" data-g="${gi}" data-set="all">all</button>
          <button class="link" data-g="${gi}" data-set="none">none</button></div>
        <div class="clist">${g.cols.map(c => `<label title="${c}"><input type="checkbox" data-col="${c}" ${visible.has(c) ? "checked" : ""}> ${c}</label>`).join("")}</div>
      </div>`).join("");
    $("colsBtn").textContent = `Columns (${visible.size}/${COLS.length}) ▾`;
  }
  function setVisible(v, persist = true) {
    visible = v;
    if (persist) {
      // saved with the annotator's files (survives closing, other ports/browsers); browser copy as fallback
      // stamped with the columns it was made against (see COLS_SIG)
      try { localStorage.setItem("annot.rawcols", JSON.stringify({ sig: COLS_SIG, columns: [...visible] })); } catch (_) {}
      if (annotator) writeFile("_settings.json", JSON.stringify({ sig: COLS_SIG, columns: [...visible] }, null, 1)).catch(() => toast("Could not save column choice", true));
    }
    renderColumnPanel();
    if (progress) renderTable();
  }
  $("colsBtn").onclick = e => { e.stopPropagation(); $("colPanel").classList.toggle("hidden"); };
  $("colPanel").addEventListener("click", e => e.stopPropagation());
  document.addEventListener("click", () => $("colPanel").classList.add("hidden"));
  $("colPanel").addEventListener("change", e => {
    const c = e.target.dataset.col; if (!c) return;
    const v = new Set(visible); e.target.checked ? v.add(c) : v.delete(c); setVisible(v);
  });
  $("colPanel").addEventListener("click", e => {
    const b = e.target.closest("[data-set]"); if (!b) return;
    const g = GROUPS[+b.dataset.g], v = new Set(visible);
    g.cols.forEach(c => v.delete(c));
    (b.dataset.set === "all" ? g.cols : b.dataset.set === "default" ? g.default : []).forEach(c => v.add(c));
    setVisible(v);
  });
  renderColumnPanel();

  const esc = s =>String(s ?? "").replace(/[&<>"]/g, ch => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[ch]));

  // ---------- table editing ----------
  const tbody = $("grid").querySelector("tbody");
  tbody.addEventListener("input", e => {
    const el = e.target.closest(".c"); if (!el) return;
    const r = rows[+el.dataset.r], c = el.dataset.c;
    r[c] = el.innerText.replace(/\n$/, "");
    const o = originalIndex(page())[rowKey(r)];
    el.parentElement.classList.toggle("edited", !o ? r[c] !== "" : (o[c] ?? "") !== r[c]);
    markDirty();
  });
  tbody.addEventListener("paste", e => {
    if (!e.target.closest(".c")) return;
    e.preventDefault();
    document.execCommand("insertText", false, (e.clipboardData || window.clipboardData).getData("text/plain"));
  });
  tbody.addEventListener("click", e => {
    const f = e.target.closest(".c.flag");
    if (f) {
      const r = rows[+f.dataset.r], c = f.dataset.c;
      r[c] = { TRUE: "FALSE", FALSE: "" }[r[c]] ?? "TRUE";
      f.innerHTML = flagGlyph(r[c]);
      const o = originalIndex(page())[rowKey(r)];
      f.parentElement.classList.toggle("edited", !o ? r[c] !== "" : (o[c] ?? "") !== r[c]);
      return markDirty();
    }
    const b = e.target.closest("[data-del]"); if (!b) return;
    rows.splice(+b.dataset.del, 1);
    renderTable(); markDirty();
  });
  tbody.addEventListener("keydown", e => {
    const el = e.target.closest(".c"); if (!el) return;
    if (e.key === "Enter" && !e.shiftKey && !e.ctrlKey && !e.altKey) {
      e.preventDefault();
      const next = tbody.querySelector(`.c[data-r="${+el.dataset.r + 1}"][data-c="${el.dataset.c}"]`);
      if (next) focusCell(next);
    } else if (e.key === "Escape") el.blur();
  });
  function focusCell(el) {
    el.focus();
    const sel = getSelection(), rg = document.createRange();
    rg.selectNodeContents(el); sel.removeAllRanges(); sel.addRange(rg);
  }
  $("addRow").onclick = () => {
    const last = rows[rows.length - 1] || {}, ref = page().rows[0] || {};
    const row = { row_source: "new", ...Object.fromEntries(COLS.map(c => [c, ""])) };
    PAGE_CONST.forEach(c => row[c] = ref[c] ?? "");
    row.ville = last.ville ?? "";
    rows.push(row);
    renderTable(); markDirty();
    const cell = tbody.querySelector(`.c[data-r="${rows.length - 1}"][data-c="titre"]`);
    if (cell) { cell.scrollIntoView({ block: "nearest" }); focusCell(cell); }
  };
  $("revert").onclick = () => {
    if (!confirm("Discard all edits on this page and restore the pipeline output?")) return;
    rows = pipelineRows(page()); renderTable(); markDirty();
  };
  $("comment").addEventListener("input", markDirty);

  // ---------- image viewer ----------
  const stage = $("stage"), img = $("page");
  const view = { s: 1, x: 0, y: 0 };
  function apply() {
    img.style.transform = `translate(${view.x}px, ${view.y}px) scale(${view.s})`;
    $("zoomLvl").textContent = Math.round(view.s * 100) + "%";
  }
  function fit(mode) {
    if (!img.naturalWidth) return;
    const W = stage.clientWidth, H = stage.clientHeight, pad = 16;
    view.s = mode === "page" ? Math.min((W - 2 * pad) / img.naturalWidth, (H - 2 * pad) / img.naturalHeight) : (W - 2 * pad) / img.naturalWidth;
    view.x = (W - img.naturalWidth * view.s) / 2;
    view.y = pad;
    apply();
  }
  function zoomAt(f, cx, cy) {
    const s = Math.max(0.05, Math.min(8, view.s * f));
    view.x = cx - (cx - view.x) * (s / view.s);
    view.y = cy - (cy - view.y) * (s / view.s);
    view.s = s; apply();
  }
  function showImage(p) {
    img.onload = () => fit("width");
    img.src = "/" + p.image.split("/").map(encodeURIComponent).join("/");
    img.alt = p.stem;
  }
  stage.addEventListener("wheel", e => {
    e.preventDefault();
    const r = stage.getBoundingClientRect();
    zoomAt(Math.exp(-e.deltaY * 0.0015), e.clientX - r.left, e.clientY - r.top);
  }, { passive: false });
  let drag = null;
  stage.addEventListener("pointerdown", e => { drag = { x: e.clientX - view.x, y: e.clientY - view.y }; stage.setPointerCapture(e.pointerId); stage.classList.add("drag"); });
  stage.addEventListener("pointermove", e => { if (!drag) return; view.x = e.clientX - drag.x; view.y = e.clientY - drag.y; apply(); });
  stage.addEventListener("pointerup", () => { drag = null; stage.classList.remove("drag"); });
  stage.addEventListener("dblclick", e => { const r = stage.getBoundingClientRect(); zoomAt(2, e.clientX - r.left, e.clientY - r.top); });
  const center = () => [stage.clientWidth / 2, stage.clientHeight / 2];
  $("zoomIn").onclick = () => zoomAt(1.25, ...center());
  $("zoomOut").onclick = () => zoomAt(0.8, ...center());
  $("fitW").onclick = () => fit("width");
  $("fitP").onclick = () => fit("page");

  // resizable split
  const divider = $("divider"), viewer = $("viewer");
  try { const h = localStorage.getItem("annot.split"); if (h) viewer.style.height = h; } catch (_) {}
  divider.addEventListener("pointerdown", e => {
    divider.setPointerCapture(e.pointerId);
    const move = ev => {
      const top = $("main").getBoundingClientRect().top, total = $("main").clientHeight;
      viewer.style.height = Math.max(10, Math.min(90, 100 * (ev.clientY - top) / total)) + "%";
    };
    const up = () => {
      divider.removeEventListener("pointermove", move); divider.removeEventListener("pointerup", up);
      try { localStorage.setItem("annot.split", viewer.style.height); } catch (_) {}
    };
    divider.addEventListener("pointermove", move); divider.addEventListener("pointerup", up);
  });

  // ---------- raw LLM output (reference only: never annotated, never saved) ----------
  function renderRaw() {
    const p = page(), ref = p.raw_rows || [];
    $("rawPage").textContent = `· ${p.year} · ${p.departement} · page ${p.page_idx + 1} of dept. · ${ref.length} row${ref.length === 1 ? "" : "s"}`;
    const cols = RAW_COLS.filter(c => c !== "file" && c !== "year" && c !== "Page");
    $("rawGrid").querySelector("thead").innerHTML =
      `<tr><th class="fix">row</th>${cols.map(c => `<th class="${WIDTH[c] || ""}" title="${c}">${label(c)}</th>`).join("")}</tr>`;
    const tb = $("rawGrid").querySelector("tbody");
    tb.innerHTML = ref.length
      ? ref.map(r => `<tr class="src-${r._source}"><td class="fix"><span class="tag ${r._source}">${r._source}</span><span class="rid">${esc(r.file_row_id)}</span></td>${
          cols.map(c => `<td><div class="c ${WIDTH[c] || ""}">${esc(r[c])}</div></td>`).join("")}</tr>`).join("")
      : `<tr><td colspan="${cols.length + 1}"><div class="empty">The LLM extracted no rows from this page.</div></td></tr>`;
  }
  // Clean / Raw view switch. The cleaned table is the one annotated; the raw view shows
  // what the LLM read off the same page and is read-only. The choice is remembered, but
  // only the clean view can be edited, so Validate/Skip switch back to it.
  function setView(v) {
    if (!progress) return;                 // nothing loaded yet
    tableView = v;
    const raw = v === "raw";
    $("rawWrap").classList.toggle("hidden", !raw);
    $("tableWrap").classList.toggle("hidden", raw);
    $("viewRaw").classList.toggle("on", raw);
    $("viewClean").classList.toggle("on", !raw);
    // the editing controls act on the cleaned table only
    for (const id of ["colsBtn", "addRow", "revert"]) $(id).disabled = raw;
    if (raw) {
      renderRaw();
      logEvent("raw_output");
      saveProgress().catch(() => {});      // the log is written with the progress files
    }
    try { localStorage.setItem("annot.view", v); } catch (_) {}
  }
  $("viewClean").onclick = () => setView("clean");
  $("viewRaw").onclick = () => setView("raw");

  // ---------- buttons & shortcuts ----------
  $("validate").onclick = () => go(1, "validated");
  $("skip").onclick = () => go(1, "skipped");
  $("prev").onclick = () => go(-1);
  $("helpBtn").onclick = () => $("help").classList.remove("hidden");
  $("helpClose").onclick = () => $("help").classList.add("hidden");
  $("doneBack").onclick = () => $("done").classList.add("hidden");
  $("doneSkipped").onclick = async () => {
    const j = firstUnfinished(true);
    $("done").classList.add("hidden");
    if (j >= 0) await loadPage(j);
  };
  $("who").onclick = () => { if (confirm(`Switch annotator (currently “${annotator}”)?`)) askName(); };

  document.addEventListener("keydown", e => {
    if (!$("login").classList.contains("hidden")) return;
    if (e.key === "Escape") { $("help").classList.add("hidden"); $("done").classList.add("hidden"); if (tableView === "raw") setView("clean"); }
    if (e.ctrlKey && e.key === "Enter") { e.preventDefault(); $("validate").click(); return; }
    if (e.altKey && e.key === "ArrowRight") { e.preventDefault(); $("skip").click(); return; }
    if (e.altKey && e.key === "ArrowLeft") { e.preventDefault(); $("prev").click(); return; }
    const typing = e.target.closest && e.target.closest("input, .c, textarea");
    if (typing || e.ctrlKey || e.altKey || e.metaKey) return;
    if (e.key === "+" || e.key === "=") $("zoomIn").click();
    else if (e.key === "-") $("zoomOut").click();
    else if (e.key === "w" || e.key === "W") fit("width");
    else if (e.key === "f" || e.key === "F") fit("page");
    else if (e.key === "r" || e.key === "R") setView(tableView === "raw" ? "clean" : "raw");
  });
  window.addEventListener("beforeunload", e => { if (baseline && unsaved()) { e.preventDefault(); e.returnValue = ""; } });

  function toast(msg, err) {
    const t = $("toast"); t.textContent = msg; t.className = "toast show" + (err ? " err" : "");
    clearTimeout(t._h); t._h = setTimeout(() => t.className = "toast", err ? 4000 : 1200);
  }

  // ---------- start ----------
  function askName() {
    $("login").classList.remove("hidden");
    $("nameInput").value = annotator || "";
    setTimeout(() => { $("nameInput").focus(); $("nameInput").select(); }, 0);
  }
  $("loginForm").addEventListener("submit", async e => {
    e.preventDefault();
    const name = $("nameInput").value.trim().replace(/[^\p{L}\p{N}_\- ]/gu, "").slice(0, 40);
    if (!name) return;
    $("login").classList.add("hidden");
    await start(name);
  });

  async function start(name) {
    annotator = name;
    try { localStorage.setItem("annot.name", name); } catch (_) {}
    $("who").textContent = "👤 " + name;
    try {
      const txt = await readFile("_progress.json");
      progress = txt ? JSON.parse(txt) : { sample_seed: M.seed, position: 0, pages: {} };
      const settings = await readFile("_settings.json");
      const saved = settings && JSON.parse(settings);
      // only a selection made against these same columns (see COLS_SIG)
      if (saved && saved.sig === COLS_SIG && Array.isArray(saved.columns)) {
        const kept = new Set(saved.columns.filter(c => COLS.includes(c)));
        if (kept.size) setVisible(kept, false);
      }
    } catch (e) {
      toast("Cannot reach the annotator server — launch it with “Launch annotator.bat”.", true);
      throw e;
    }
    // resume at the saved position, unless that page is finished: then go to the next unfinished one
    let i = progress.position || 0;
    const s = PAGES[i] && progress.pages[PAGES[i].stem];
    if (s && s.status) { const j = firstUnfinishedFrom(i); if (j >= 0) i = j; }
    await loadPage(i);
  }
  function firstUnfinishedFrom(i) {
    for (let k = 0; k < PAGES.length; k++) {
      const j = (i + k) % PAGES.length, s = progress.pages[PAGES[j].stem];
      if (!s || !s.status) return j;
    }
    return -1;
  }

  if (location.protocol === "file:") {
    document.body.innerHTML = `<div class="card" style="margin:60px auto">Please open the annotator by double-clicking <b>Launch annotator.bat</b> in the annotator folder.</div>`;
    return;
  }
  // the name is asked at every opening; the last one used is only pre-filled
  try { annotator = localStorage.getItem("annot.name"); } catch (_) {}
  askName();
})();
