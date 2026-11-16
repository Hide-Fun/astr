(() => {
  "use strict";
  const data = JSON.parse(document.getElementById("astr-data").textContent);
  const app = document.getElementById("app");
  const dialog = document.getElementById("detail");
  const detailBody = document.getElementById("detail-body");
  const byId = new Map(data.runs.map(run => [run.id, run]));
  const operationById = new Map(data.operations.map(op => [op.id, op]));
  const networkById = new Map(data.network.nodes.map(node => [node.id, node]));
  const labels = {
    succeeded: "成功", failed: "失敗", timed_out: "時間切れ", children_terminated: "子処理を停止",
    launch_failed: "起動失敗", observer_failed: "観測失敗", source_changed: "コード変更で停止",
    unavailable: "実行不可", not_run: "未実行", pending: "待機", running: "実行中", excluded: "除外",
  };
  const groups = ["success", "failure", "waiting", "excluded"];
  const groupLabels = { success: "成功", failure: "失敗・停止", waiting: "未実行・未完了", excluded: "除外" };
  const statusGroup = status => status === "succeeded" ? "success" : status === "excluded" ? "excluded"
    : ["unavailable", "not_run", "pending", "running"].includes(status) ? "waiting" : "failure";
  const seconds = value => value == null ? "計測なし" : `${Number(value).toFixed(2)} 秒`;
  const text = value => value == null ? "—" : String(value);
  const state = { tab: "dependencies", scope: "all", search: "", tablePage: 0, durationPage: 0, external: false, code: false };
  let observers = [], graphSerial = 0, previousFocus = null;
  document.title = data.title;

  function el(tag, className, value) {
    const node = document.createElement(tag);
    if (className) node.className = className;
    if (value != null) node.textContent = String(value);
    return node;
  }
  function button(label, action, className = "") {
    const node = el("button", className, label);
    node.type = "button";
    node.addEventListener("click", action);
    return node;
  }
  function statusBadge(status) {
    return el("span", `status ${statusGroup(status)}`, labels[status] || status);
  }
  function openDetail(title, body) {
    if (!dialog.open) previousFocus = document.activeElement;
    document.getElementById("detail-title").textContent = title;
    detailBody.replaceChildren(body);
    if (!dialog.open) dialog.showModal();
    dialog.scrollTop = 0;
  }
  document.getElementById("close-detail").addEventListener("click", () => dialog.close());
  dialog.addEventListener("click", event => { if (event.target === dialog) dialog.close(); });
  dialog.addEventListener("close", () => { if (previousFocus?.isConnected) previousFocus.focus({ preventScroll: true }); });
  function evidenceDetails(value, label = "元の記録（JSON）") {
    const detail = el("details");
    detail.append(el("summary", "", label), el("pre", "", JSON.stringify(value, null, 2)));
    return detail;
  }
  function sourceDetail(title, rows) {
    const body = el("div");
    body.append(el("p", "caption", "保存されたaudit.jsonから抽出した、現在の表示範囲の記録です。数値は丸めずに保持しています。"),
      el("pre", "", JSON.stringify(rows, null, 2)));
    openDetail(title, body);
  }
  function section(title, rows = null) {
    const node = el("section", "section");
    const header = el("div", "section-header");
    header.append(el("h2", "", title));
    if (rows) header.append(button("元の記録", () => sourceDetail(title, rows), "ghost"));
    node.append(header);
    return node;
  }
  function inScope(script) {
    if (state.scope === "all") return true;
    return script.startsWith(`${state.scope.slice(5)}/`);
  }
  function currentView() {
    const runs = data.runs.filter(run => inScope(run.script));
    const ids = new Set(runs.map(run => run.id));
    const edges = data.network.edges.flatMap(edge => {
      const operationIds = edge.operationIds.filter(id => ids.has(operationById.get(id).runId));
      if (!operationIds.length) return [];
      const uncertain = operationIds.some(id => {
        const op = operationById.get(id);
        return op.status !== "returned" || !op.resolved || !op.counted;
      });
      return [{ ...edge, operationIds, uncertain }];
    });
    const networkIds = new Set([...runs.map(run => `run:${run.id}`), ...edges.flatMap(edge => [edge.from, edge.to])]);
    return {
      runs,
      dependencies: data.dependencies.filter(edge => ids.has(edge.from) && ids.has(edge.to)),
      operations: data.operations.filter(op => ids.has(op.runId)),
      overwrites: data.overwrites.filter(op => ids.has(op.runId)),
      network: { nodes: data.network.nodes.filter(node => networkIds.has(node.id)), edges,
        layouts: Object.fromEntries(Object.entries(data.network.layouts).map(([key, points]) => [key, points.filter(point => networkIds.has(point.id))])) },
    };
  }
  function exportView() {
    const view = currentView();
    const payload = { ...data, ...view, selectedScope: state.scope, baselineOnly: data.baselineOnly.filter(inScope) };
    const url = URL.createObjectURL(new Blob([JSON.stringify(payload, null, 2)], { type: "application/json" }));
    const a = el("a");
    a.href = url;
    a.download = `astr-${data.project.replace(/[^\w.-]+/g, "_")}.json`;
    a.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  }
  function metadata() {
    const body = el("div"), dl = el("dl", "metadata");
    const fields = [
      ["対象プロジェクト", data.project], ["入力JSON", data.sources.audit], ["比較元JSON", data.sources.baseline],
      ["astr / 結果形式", `${data.toolVersion} / ${data.schemaVersion}`], ["監査処理の状態", data.status],
      ["実行観測の範囲", data.coverage], ["HTML生成日時", data.generatedAt],
    ];
    for (const [name, value] of fields) { dl.append(el("dt", "", name), el("dd", "", text(value))); }
    body.append(dl, el("h3", "", "読み方"));
    const ul = el("ul");
    for (const line of [
      "実行結果の成否はruntime.runsの記録です。未実行、除外、時間切れを成功や通常の失敗に置き換えません。",
      "ネットワーク図は記録された呼出元のスクリプトに入出力をつなぎます。プロジェクト内の呼出元が特定できない操作は、実行入口につなぎます。",
      "読込みはファイルからスクリプトへ、書込みはスクリプトからファイルへの矢印です。同じプロセス内のスクリプト間でも、ファイルを介した読み書きを表示します。",
      "線は保存されたR APIの観測です。失敗・未完了、パス未確定、図デバイス・sinkの開始は破線です。線のない処理にも未観測の入出力があり得ます。",
      "同じファイルの複数の版は一つのノードにまとめます。書込みと読込みの線だけでは、どの版を読んだかは決まりません。ファイルの詳細で、記録された版に基づく依存候補を確認できます。",
      "初期表示は作業コピー内のデータ・図ファイルです。外部ファイルと読込み先のRコードは切替で表示できます。パス未確定の操作は別々のノードに残します。",
      "ファイル数は計上対象APIが正常に戻った、作業コピー内の異なるパス数です。上書きは操作回数です。図デバイス・sinkの開始は完成したファイルの書込みには数えません。",
      "比較元はscriptの相対パスで照合します。共通の対象だけを比較し、コードMD5と記録された作業ディレクトリ・引数・時間上限の差を表示します。入力データや全実行環境の一致は保証しません。",
      "このHTMLの生成は対象コードを実行しません。表示したパスやログを読みに行かず、読み込んだJSONだけを使います。",
    ]) ul.append(el("li", "", line));
    body.append(ul, evidenceDetails(data.limitations, "元の監査に記録された観測上の制限"));
    if (data.issues.length) body.append(evidenceDetails(data.issues, "観測・実行制御の注意"));
    openDetail("記録の概要と集計方法", body);
  }

  const header = el("header", "app-header"), headerInner = el("div", "header-inner");
  const headerRow = el("div", "header-row"), headerActions = el("div", "header-actions");
  headerActions.append(button("記録の概要", metadata, "ghost"), button("表示範囲JSON", exportView));
  headerRow.append(el("h1", "", data.title), headerActions);
  const tabs = el("nav", "tabs");
  tabs.setAttribute("role", "tablist");
  tabs.setAttribute("aria-label", "表示する内容");
  const tabButtons = new Map();
  for (const [id, label] of [["dependencies", "入出力ネットワーク"], ["execution", "実行結果"]]) {
    const node = button(label, () => {
      state.tab = id;
      render();
      window.scrollTo({ top: 0, behavior: "auto" });
    });
    node.id = `tab-${id}`;
    node.setAttribute("role", "tab");
    node.setAttribute("aria-controls", "panel");
    node.addEventListener("keydown", event => {
      if (!["ArrowLeft", "ArrowRight"].includes(event.key)) return;
      event.preventDefault();
      const other = [...tabButtons.values()].find(button => button !== node);
      other.click(); other.focus();
    });
    tabButtons.set(id, node); tabs.append(node);
  }
  headerInner.append(headerRow, tabs); header.append(headerInner);
  const main = el("main"), toolbar = el("div", "toolbar");
  const scopeLabel = el("label", "", "表示範囲"), scopeSelect = el("select");
  scopeSelect.id = "scope";
  scopeSelect.setAttribute("aria-label", "表示範囲");
  const addScope = (value, label) => { const option = el("option", "", label); option.value = value; scopeSelect.append(option); };
  addScope("all", `すべて (${data.runs.length}本)`);
  const directories = new Set();
  for (const run of data.runs) {
    const parts = run.script.split("/");
    for (let i = 1; i < parts.length; i++) directories.add(parts.slice(0, i).join("/"));
  }
  for (const dir of [...directories].sort()) addScope(`path:${dir}`, `${dir}/ (${data.runs.filter(run => run.script.startsWith(`${dir}/`)).length}本)`);
  scopeSelect.addEventListener("change", () => { state.scope = scopeSelect.value; state.durationPage = 0; state.tablePage = 0; render(); });
  scopeLabel.append(scopeSelect);
  const resetScope = button("すべてに戻す", () => { state.scope = "all"; scopeSelect.value = "all"; state.durationPage = 0; state.tablePage = 0; render(); }, "ghost");
  toolbar.append(scopeLabel, resetScope, el("span", "coverage", `観測範囲: ${data.coverage === "completed" ? "対応するR API" : "一部"}`));
  const notices = el("div"), summaryHost = el("div"), panel = el("div");
  panel.id = "panel"; panel.setAttribute("role", "tabpanel");
  const footer = el("footer", "", `${data.project} · 保存済みの実行観測 · astr ${data.toolVersion}`);
  main.append(toolbar, notices, summaryHost, panel, footer); app.append(header, main);

  function stackRow(label, runs) {
    const row = el("div", "stack-row"), stack = el("div", "stack");
    row.append(el("span", "", label));
    for (const group of groups) {
      const count = runs.filter(run => statusGroup(run.status) === group).length;
      if (!count) continue;
      const mark = el("span", `segment ${group}`);
      mark.style.width = `${count / runs.length * 100}%`;
      mark.title = `${groupLabels[group]} ${count}本`;
      stack.append(mark);
    }
    stack.setAttribute("role", "img");
    stack.setAttribute("aria-label", groups.map(group => `${groupLabels[group]} ${runs.filter(run => statusGroup(run.status) === group).length}本`).join("、"));
    row.append(stack, el("span", "", `${runs.filter(run => run.status === "succeeded").length} / ${runs.length}`));
    return row;
  }
  function summary(runs) {
    const node = section(data.baseline ? "実行結果と比較" : "実行結果", runs);
    const grid = el("div", "summary"), stat = el("div", "big-stat"), bars = el("div", "summary-bars");
    const count = runs.filter(run => run.status === "succeeded").length;
    const number = el("strong", "", count); number.append(el("small", "", ` / ${runs.length}`));
    stat.append(el("span", "", "現在の範囲で成功したスクリプト"), number);
    if (!runs.length) stat.append(el("span", "", "実行記録がありません"));
    bars.append(stackRow("今回", runs));
    const matched = runs.filter(run => run.before != null);
    if (data.baseline) {
      if (matched.length) {
        bars.append(stackRow("比較元", matched.map(run => run.before)));
        if (matched.length !== runs.length) bars.append(stackRow("今回共通", matched));
        const delta = matched.filter(run => run.status === "succeeded").length - matched.filter(run => run.before.status === "succeeded").length;
        stat.append(el("span", "", `共通${matched.length}本の成功数: ${delta > 0 ? "+" : ""}${delta}本`));
        bars.append(el("p", "caption comparison-note", `比較元は共通${matched.length}本。今回のみ${runs.length - matched.length}本、比較元のみ${data.baselineOnly.filter(inScope).length}本。`));
        const changed = matched.filter(run => run.sourceComparison === "changed").length;
        const unknown = matched.filter(run => run.sourceComparison === "unknown").length;
        const settings = matched.filter(run => run.settingsChanged).length;
        bars.append(el("p", "caption comparison-note", `共通対象のコード: 一致${matched.length - changed - unknown}本 / 変更${changed}本 / 未確認${unknown}本。記録された実行条件の変更${settings}本。`));
      } else bars.append(el("p", "caption", "比較元と共通するscriptパスがありません。成功数の差は計算していません。"));
    }
    const legend = el("div", "legend");
    for (const group of groups) {
      const count = runs.filter(run => statusGroup(run.status) === group).length;
      if (!count) continue;
      const item = el("span", group); item.append(el("i"), document.createTextNode(`${groupLabels[group]} ${count}本`)); legend.append(item);
    }
    bars.append(legend); grid.append(stat, bars); node.append(grid);
    return node;
  }
  function networkDetail(node, view) {
    if (node.kind === "script") {
      const body = el("div"), own = view.operations.filter(op => op.script === node.path && (state.external || op.scope !== "external"));
      const sourceReads = view.operations.filter(op => op.resource === "code" && op.resolved && op.scope === "workspace" && op.path === node.path);
      const list = el("div", "file-runs"), runIds = new Set([...own, ...sourceReads].map(op => op.runId));
      if (view.runs.some(run => run.id === node.runId)) runIds.add(node.runId);
      for (const id of runIds) {
        const run = byId.get(id), item = button(run.script, () => runDetail(run), "row-link");
        item.append(statusBadge(run.status)); list.append(item);
      }
      if (runIds.size) body.append(el("h3", "", "実行記録"), list);
      body.append(fileRecords("読込みの記録", own.filter(op => op.action === "read")),
        fileRecords("書込み・出力先の開始記録", own.filter(op => op.action === "write")));
      if (sourceReads.length) body.append(fileRecords("このスクリプトを読み込んだ記録", sourceReads));
      openDetail(node.path, body);
      return;
    }
    const body = el("div");
    const edges = view.network.edges.filter(edge => edge.fileId === node.id);
    const operations = edges.flatMap(edge => edge.operationIds.map(id => operationById.get(id)));
    body.append(el("p", "detail-path", node.path || "パス未解決"));
    if (!node.resolved) body.append(el("p", "caption", "ファイルの同一性が未確定のため、この操作を独立したノードで示しています。"));
    const list = el("div", "file-runs");
    for (const scriptId of new Set(edges.map(edge => edge.scriptId))) {
      const script = networkById.get(scriptId);
      list.append(button(script.path, () => networkDetail(script, view), "row-link"));
    }
    body.append(el("h3", "", "このファイルにアクセスした処理"), list,
      fileRecords("読込みの記録", operations.filter(op => op.action === "read")),
      fileRecords("書込み・出力先の開始記録", operations.filter(op => op.action === "write")));
    const candidates = view.dependencies.filter(edge => node.scope === "workspace" && edge.path === node.path);
    if (candidates.length) {
      const block = el("div", "io-header"); block.append(el("h3", "", "記録された版に基づく依存候補"));
      for (const row of candidates) {
        const item = el("div", "evidence");
        item.append(el("code", "", `${row.fromScript} → ${row.toScript}`),
          el("span", "", `${row.versionId} · ${row.versionStatus}`),
          el("span", "", `書込み ${row.writeOperation} → 読込み ${row.readOperation}`));
        block.append(item);
      }
      body.append(block);
    }
    openDetail(node.path || "パス未解決", body);
  }
  function accessDetail(edge) {
    const body = el("div"), from = networkById.get(edge.from), to = networkById.get(edge.to);
    body.append(el("p", "path-route", `${from.path || "パス未解決"} → ${to.path || "パス未解決"}`));
    if (edge.kind === "device") body.append(el("p", "caption", "図デバイスを開いた記録です。図ファイルの完成を確認した書込みではありません。"));
    if (edge.kind === "stream") body.append(el("p", "caption", "sinkでファイルへの出力を開始した記録です。出力の完了や接続の終了は観測していません。"));
    body.append(fileRecords("この接続の観測", edge.operationIds.map(id => operationById.get(id))));
    openDetail(edge.kind === "read" ? "読込み" : edge.kind === "device" ? "図デバイスの開始" : edge.kind === "stream" ? "sink出力の開始" : "書込み", body);
  }
  function dependencyPanel(view) {
    const graph = section("スクリプトとファイルの入出力");
    const edges = view.network.edges.filter(edge => (state.code || edge.resource !== "code") &&
      (state.external || networkById.get(edge.fileId).scope !== "external"));
    const ids = new Set([...view.runs.map(run => `run:${run.id}`), ...edges.flatMap(edge => [edge.from, edge.to])]);
    const nodes = view.network.nodes.filter(node => ids.has(node.id));
    const files = nodes.filter(node => node.kind === "file");
    const unresolved = files.filter(node => !node.resolved).length;
    const callsites = new Set(edges.map(edge => edge.scriptId));
    const sourceReads = new Set(edges.filter(edge => edge.resource === "code").map(edge => edge.fileId));
    const visibleRuns = new Set(view.runs.map(run => run.id));
    const meta = el("div", "graph-meta");
    meta.append(el("span", "", `${nodes.length - files.length} スクリプト`), el("span", "", `${files.length - unresolved} ファイル`),
      el("span", "", `${edges.length} 接続`), el("span", "", `成功 ${view.runs.filter(run => run.status === "succeeded").length} / ${view.runs.length}`));
    if (unresolved) meta.append(el("span", "", `${unresolved} パス未確定`));
    const controls = el("div", "network-controls"), filters = el("div", "network-filters");
    for (const [key, label] of [["external", "外部ファイル"], ["code", "読込み先のRコード"]]) {
      const control = el("label"), input = el("input"); input.type = "checkbox"; input.checked = state[key];
      input.addEventListener("change", () => { state[key] = input.checked; render(); });
      control.append(input, document.createTextNode(label)); filters.append(control);
    }
    const zoomControls = el("div", "zoom-controls"), search = el("input"), searchCount = el("span", "caption");
    search.type = "search"; search.placeholder = "ファイル・スクリプトを検索";
    search.setAttribute("aria-label", "ネットワーク内を検索");
    controls.append(filters, zoomControls);
    graph.append(meta, controls);
    if (!nodes.length) { graph.append(el("p", "empty", "この範囲には実行記録がありません。")); return graph; }
    const ns = "http://www.w3.org/2000/svg";
    const svgElement = (tag, attributes = {}, value = null) => {
      const element = document.createElementNS(ns, tag);
      for (const [key, item] of Object.entries(attributes)) element.setAttribute(key, String(item));
      if (value != null) element.textContent = value;
      return element;
    };
    const canvas = svgElement("svg", { class: "network-canvas", role: "group", tabindex: 0, "aria-label": "入出力ネットワーク図" });
    const serial = graphSerial++, defs = svgElement("defs"), edgeLayer = svgElement("g"), nodeLayer = svgElement("g");
    canvas.append(defs, edgeLayer, nodeLayer);
    const colors = { read: "#6288a7", write: "#398369", device: "#b18b50", stream: "#b18b50" };
    for (const [kind, color] of Object.entries(colors)) {
      const marker = svgElement("marker", { id: `network-arrow-${serial}-${kind}`, markerWidth: 8, markerHeight: 8, refX: 7, refY: 4, orient: "auto", markerUnits: "userSpaceOnUse" });
      marker.append(svgElement("path", { d: "M0,0 L8,4 L0,8 Z", fill: color })); defs.append(marker);
    }
    const layoutKey = `${state.external ? "all" : "workspace"}-${state.code ? "all" : "data"}`;
    const positions = new Map(data.network.layouts[layoutKey].map(point => [point.id, point]));
    const nodeElements = new Map(), edgeElements = new Map(), neighbors = new Map(nodes.map(node => [node.id, new Set([node.id])]));
    const label = value => value.length > 26 ? `${value.slice(0, 13)}…${value.slice(-12)}` : value;
    const bounds = selected => {
      const points = selected.map(node => positions.get(node.id));
      const left = Math.min(...points.map(point => point.x)) - 125, top = Math.min(...points.map(point => point.y)) - 46;
      return { x: left, y: top, width: Math.max(...points.map(point => point.x)) + 125 - left, height: Math.max(...points.map(point => point.y)) + 46 - top };
    };
    let camera = bounds(nodes), dragging = null, query = "", matches = nodes, autoFit = true;
    const paintCamera = () => canvas.setAttribute("viewBox", `${camera.x} ${camera.y} ${camera.width} ${camera.height}`);
    const fit = (selected = nodes) => {
      if (!selected.length || !canvas.clientWidth || !canvas.clientHeight) return;
      const b = bounds(selected), scale = Math.max(b.width / canvas.clientWidth, b.height / canvas.clientHeight, 0.8);
      camera = { x: b.x + b.width / 2 - canvas.clientWidth * scale / 2, y: b.y + b.height / 2 - canvas.clientHeight * scale / 2,
        width: canvas.clientWidth * scale, height: canvas.clientHeight * scale };
      paintCamera();
    };
    const zoom = (factor, x = 0.5, y = 0.5) => {
      const width = Math.max(160, Math.min(100000, camera.width / factor)), ratio = width / camera.width;
      camera = { x: camera.x + camera.width * x * (1 - ratio), y: camera.y + camera.height * y * (1 - ratio), width, height: camera.height * ratio };
      autoFit = false; paintCamera();
    };
    const highlight = focused => {
      const selected = focused ? neighbors.get(focused) : query ? new Set(matches.map(node => node.id)) : null;
      for (const [id, element] of nodeElements) element.classList.toggle("dim", selected != null && !selected.has(id));
      for (const edge of edges) edgeElements.get(edge.id).classList.toggle("dim", selected != null &&
        (focused ? edge.from !== focused && edge.to !== focused : !selected.has(edge.from) && !selected.has(edge.to)));
    };
    const pairs = new Set(edges.map(edge => JSON.stringify([edge.from, edge.to])));
    for (const edge of edges) {
      neighbors.get(edge.from).add(edge.to); neighbors.get(edge.to).add(edge.from);
      const from = positions.get(edge.from), to = positions.get(edge.to), dx = to.x - from.x, dy = to.y - from.y;
      const endpoint = (node, direction) => {
        const fraction = Math.min(110 / Math.max(Math.abs(dx), 0.001), 32 / Math.max(Math.abs(dy), 0.001));
        return { x: node.x + direction * dx * fraction, y: node.y + direction * dy * fraction };
      };
      const start = endpoint(from, 1), end = endpoint(to, -1), length = Math.hypot(dx, dy) || 1;
      const curve = pairs.has(JSON.stringify([edge.to, edge.from])) ? 26 : 8;
      const route = `M${start.x},${start.y} Q${(start.x + end.x) / 2 - dy / length * curve},${(start.y + end.y) / 2 + dx / length * curve} ${end.x},${end.y}`;
      const name = edge.kind === "read" ? "読込み" : edge.kind === "device" ? "図デバイス開始" : edge.kind === "stream" ? "sink出力開始" : "書込み";
      const group = svgElement("g", { class: `network-edge ${edge.kind}${edge.uncertain ? " uncertain" : ""}`, role: "button", tabindex: 0,
        "aria-label": `${name}: ${networkById.get(edge.from).path || "パス未解決"} → ${networkById.get(edge.to).path || "パス未解決"}、${edge.operationIds.length}操作` });
      group.append(svgElement("title", {}, `${name} · ${edge.operationIds.length}操作${edge.uncertain ? " · 失敗・未完了・未確定を含む" : ""}`),
        svgElement("path", { d: route, class: "edge-hit" }),
        svgElement("path", { d: route, class: "edge-line", stroke: colors[edge.kind], "marker-end": `url(#network-arrow-${serial}-${edge.kind})` }));
      group.addEventListener("click", () => accessDetail(edge));
      group.addEventListener("keydown", event => { if (["Enter", " "].includes(event.key)) { event.preventDefault(); accessDetail(edge); } });
      edgeElements.set(edge.id, group); edgeLayer.append(group);
    }
    for (const node of nodes) {
      const point = positions.get(node.id), run = visibleRuns.has(node.runId) ? byId.get(node.runId) : null;
      const parts = (node.path || "パス未解決").split("/");
      const name = parts.pop(), directory = parts.join("/") || ".";
      const status = run && run.status !== "excluded" ? run.status : null;
      const detail = labels[status] || (callsites.has(node.id) ? "入出力あり" : sourceReads.has(node.id) ? "Rコードの読込先" : labels[run?.status]);
      const group = svgElement("g", { class: `network-node ${node.kind}${status ? ` ${statusGroup(status)}` : ""}${node.resolved ? "" : " unresolved"}`,
        transform: `translate(${point.x},${point.y})`, role: "button", tabindex: 0, "data-node": node.id,
        "aria-label": `${node.kind === "script" ? "スクリプト" : "ファイル"}: ${node.path || "パス未解決"}${detail ? `、${detail}` : ""}。詳細を見る` });
      group.append(svgElement("title", {}, node.path || "パス未解決"), svgElement("rect", { x: -110, y: -32, width: 220, height: 64, rx: node.kind === "script" ? 8 : 22 }),
        svgElement("text", { x: -94, y: -9, class: "network-kind" }, node.kind === "script" ? `R · ${detail}` : node.resolved ? (node.scope === "external" ? "FILE · 外部" : "FILE") : "FILE · パス未確定"),
        svgElement("text", { x: -94, y: 9, class: "network-name" }, label(name)),
        svgElement("text", { x: -94, y: 24, class: "network-directory" }, label(directory)));
      group.addEventListener("click", () => networkDetail(node, view));
      group.addEventListener("keydown", event => { if (["Enter", " "].includes(event.key)) { event.preventDefault(); networkDetail(node, view); } });
      group.addEventListener("pointerenter", () => highlight(node.id)); group.addEventListener("pointerleave", () => highlight(null));
      group.addEventListener("focus", () => highlight(node.id)); group.addEventListener("blur", () => highlight(null));
      nodeElements.set(node.id, group); nodeLayer.append(group);
    }
    zoomControls.append(button("−", () => zoom(0.8)), button("＋", () => zoom(1.25)), button("全体表示", () => { autoFit = true; fit(); }));
    zoomControls.children[0].setAttribute("aria-label", "ネットワークを縮小"); zoomControls.children[1].setAttribute("aria-label", "ネットワークを拡大");
    const searchRow = el("div", "network-search"); searchRow.append(search, searchCount); graph.append(searchRow, canvas);
    search.addEventListener("input", () => {
      query = search.value.trim().toLocaleLowerCase(); matches = nodes.filter(node => (node.path || "パス未解決").toLocaleLowerCase().includes(query));
      searchCount.textContent = query ? `${matches.length}件 · Enterで移動` : ""; highlight(null);
    });
    search.addEventListener("keydown", event => { if (event.key === "Enter" && matches.length) { autoFit = false; fit(matches); } });
    canvas.addEventListener("pointerdown", event => {
      if (event.button !== 0 || event.target.closest("[role=button]")) return;
      dragging = { x: event.clientX, y: event.clientY, camera: { ...camera } }; canvas.setPointerCapture(event.pointerId); canvas.classList.add("panning");
    });
    canvas.addEventListener("pointermove", event => {
      if (!dragging) return; autoFit = false;
      camera.x = dragging.camera.x - (event.clientX - dragging.x) * camera.width / canvas.clientWidth;
      camera.y = dragging.camera.y - (event.clientY - dragging.y) * camera.height / canvas.clientHeight; paintCamera();
    });
    const stopDrag = () => { dragging = null; canvas.classList.remove("panning"); };
    canvas.addEventListener("pointerup", stopDrag); canvas.addEventListener("pointercancel", stopDrag);
    canvas.addEventListener("wheel", event => {
      if (!event.ctrlKey) return; event.preventDefault(); const rect = canvas.getBoundingClientRect();
      zoom(Math.exp(-event.deltaY * 0.008), (event.clientX - rect.left) / rect.width, (event.clientY - rect.top) / rect.height);
    }, { passive: false });
    canvas.addEventListener("keydown", event => {
      if (event.target !== canvas) return;
      const shifts = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] };
      if (shifts[event.key]) { event.preventDefault(); autoFit = false; camera.x += shifts[event.key][0] * camera.width / 8; camera.y += shifts[event.key][1] * camera.height / 8; paintCamera(); }
      else if (["+", "=", "-", "0"].includes(event.key)) { event.preventDefault(); if (event.key === "0") fit(); else zoom(event.key === "-" ? 0.8 : 1.25); }
    });
    const legend = el("div", "network-legend");
    for (const [kind, name] of [["script", "スクリプト"], ["file", "ファイル"], ["read", "読込み →"], ["write", "書込み →"], ["uncertain", "破線: 失敗・未完了・パス未確定・図デバイス・sink開始"]]) {
      legend.append(el("span", kind, name));
    }
    graph.append(legend, el("p", "caption", "ドラッグで移動、＋/−で拡大縮小。ノードや線を選ぶと詳細を表示します。同じファイルの複数版は一つにまとめています。どの版を読んだかは、ファイルの詳細にある依存候補で確認できます。"));
    const observer = new ResizeObserver(() => { if (autoFit) fit(); }); observer.observe(canvas); observers.push(observer);
    requestAnimationFrame(() => fit());
    return graph;
  }
  function pager(total, page, size, update) {
    const node = el("div", "pager");
    const previous = button("前へ", () => update(page - 1)), next = button("次へ", () => update(page + 1));
    previous.disabled = page === 0; next.disabled = (page + 1) * size >= total;
    node.append(el("span", "", total ? `${page * size + 1}–${Math.min(total, (page + 1) * size)} / ${total}本` : "0本"), previous, next);
    return node;
  }
  function executionPanel(view) {
    const container = el("div"), unusual = view.runs.filter(run => !["succeeded", "excluded"].includes(run.status));
    const exceptions = section("成功以外の実行", unusual), cards = el("div", "exceptions");
    for (const run of unusual) {
      const card = button("", () => runDetail(run), `exception ${statusGroup(run.status)}`);
      card.append(statusBadge(run.status), el("code", "", run.script), el("p", "", run.reason || "詳しい理由は記録されていません。")); cards.append(card);
    }
    exceptions.append(cards);
    if (!unusual.length) exceptions.append(el("p", "empty", "この範囲に失敗・停止・未実行の記録はありません。除外は下の実行記録に残しています。"));
    const duration = section("実行順と所要時間", view.runs), chart = el("div");
    const max = view.runs.reduce((largest, run) => Math.max(largest, run.seconds || 0), 1), size = 40;
    const drawDuration = () => {
      chart.replaceChildren();
      if (!view.runs.length) { chart.append(el("p", "empty", "所要時間の実行記録がありません。")); return; }
      state.durationPage = Math.min(state.durationPage, Math.max(0, Math.ceil(view.runs.length / size) - 1));
      const axis = el("div", "chart-axis"), ticks = el("div", "chart-ticks");
      for (let i = 0; i < 5; i++) ticks.append(el("span", "", (max * i / 4).toFixed(1)));
      axis.append(el("span", "", "スクリプト（実行順）"), ticks, el("span", "", "秒")); chart.append(axis);
      const rows = el("div", "duration-rows");
      view.runs.slice(state.durationPage * size, (state.durationPage + 1) * size).forEach(run => {
        const row = button("", () => runDetail(run), `duration-row ${statusGroup(run.status)}`), track = el("span", "duration-track");
        row.title = `${run.script} · ${labels[run.status]} · ${seconds(run.seconds)}`;
        row.setAttribute("aria-label", `${row.title}。詳細を見る`);
        if (run.seconds != null) { const fill = el("span", "duration-fill"); fill.style.width = `${run.seconds / max * 100}%`; track.append(fill); }
        row.append(el("span", "duration-name", `${String(run.order).padStart(2, "0")}  ${run.script}`), track, el("span", "duration-value", run.seconds == null ? "計測なし" : run.seconds.toFixed(2)));
        rows.append(row);
      });
      chart.append(rows);
      if (view.runs.length > size) chart.append(pager(view.runs.length, state.durationPage, size, page => { state.durationPage = page; drawDuration(); }));
    };
    drawDuration(); duration.append(chart, el("p", "caption", "番号は保存された実行一覧の順序です。各プロセスの経過時間を示し、監査全体の所要時間ではありません。計測なしを0秒には置き換えていません。"));
    container.append(exceptions, duration, recordsTable(view.runs));
    return container;
  }
  function recordsTable(runs) {
    const sectionNode = section("実行記録", runs), controls = el("div", "table-controls"), search = el("input");
    search.type = "search"; search.placeholder = "スクリプト名・状態・理由で検索"; search.setAttribute("aria-label", "実行記録を検索"); search.value = state.search;
    controls.append(search); sectionNode.append(controls);
    const host = el("div"); sectionNode.append(host);
    const draw = () => {
      const needle = state.search.toLocaleLowerCase();
      const rows = runs.filter(run => `${run.script} ${labels[run.status]} ${run.reason || ""}`.toLocaleLowerCase().includes(needle));
      const size = 20; state.tablePage = Math.min(state.tablePage, Math.max(0, Math.ceil(rows.length / size) - 1));
      const wrap = el("div", "table-wrap"), table = el("table"), head = el("thead"), headerRow = el("tr"), body = el("tbody");
      table.setAttribute("aria-label", "スクリプトごとの実行記録");
      const titles = ["スクリプト", ...(data.baseline ? ["比較元"] : []), "今回", "秒", "読込み", "書込み", "上書き操作"];
      titles.forEach((title, index) => headerRow.append(el("th", index >= titles.length - 4 ? "numeric" : "", title)));
      head.append(headerRow);
      for (const run of rows.slice(state.tablePage * size, (state.tablePage + 1) * size)) {
        const row = el("tr"), name = el("td"), link = button(run.script, () => runDetail(run), "row-link mono"); name.append(link); row.append(name);
        if (data.baseline) { const cell = el("td"); cell.append(run.before ? statusBadge(run.before.status) : document.createTextNode("比較元になし")); row.append(cell); }
        const status = el("td"); status.append(statusBadge(run.status)); row.append(status);
        for (const value of [run.seconds == null ? "—" : run.seconds.toFixed(2), run.readFiles, run.writeFiles, run.overwrites]) row.append(el("td", "numeric", value));
        body.append(row);
      }
      table.append(head, body); wrap.append(table); host.replaceChildren(wrap);
      if (!rows.length) host.append(el("p", "empty", "条件に合う実行記録がありません。"));
      host.append(pager(rows.length, state.tablePage, size, page => { state.tablePage = page; draw(); }));
    };
    search.addEventListener("input", () => { state.search = search.value; state.tablePage = 0; draw(); }); draw();
    sectionNode.append(el("p", "caption", "読込み・書込みは、正常に戻った計上対象APIの異なるファイル数（作業コピー内）。上書きは操作回数です。行を選ぶと対象ファイルや観測IDを確認できます。"));
    return sectionNode;
  }
  function fileRecords(title, operations) {
    const block = el("div", "io-header"), list = el("ul", "file-list"), files = new Map();
    block.append(el("h3", "", title));
    for (const op of operations) {
      const key = JSON.stringify([op.path || op.id, op.scope, op.resource]);
      if (!files.has(key)) files.set(key, []); files.get(key).push(op);
    }
    for (const records of files.values()) {
      const op = records[0], item = el("li");
      item.append(el("code", "", op.path || "パス未解決"));
      const meta = el("div", "file-meta");
      meta.append(el("span", "", [...new Set(records.map(op => op.api))].join(" / ")), el("span", "", `${records.length} 操作`),
        el("span", "", op.scope === "external" ? "外部" : op.scope === "unknown" ? "範囲不明" : "作業コピー内"));
      if (records.some(op => op.status !== "returned")) meta.append(el("span", "", "失敗・未完了を含む"));
      if (records.some(op => !op.counted)) meta.append(el("span", "", "出力先の開始（書込み数に含めない）"));
      item.append(meta);
      const details = el("details"); details.append(el("summary", "", "観測ID・呼出元・状態"));
      for (const record of records) {
        const evidence = el("div", "evidence");
        evidence.append(el("code", "", record.id), el("span", "", `${record.source || "呼出元未特定"}${record.line == null ? "" : `:${record.line}`} · ${record.status} · ${record.effect}`));
        if (record.pathReason) evidence.append(el("span", "", `パス: ${record.pathReason}`));
        if (record.message) evidence.append(el("span", "", record.message)); details.append(evidence);
      }
      item.append(details); list.append(item);
    }
    block.append(list);
    if (!operations.length) block.append(el("p", "caption", "観測記録なし"));
    return block;
  }
  function runDetail(run) {
    const body = el("div"), summary = el("div", "detail-summary");
    summary.append(statusBadge(run.status), el("span", "", seconds(run.seconds)), el("span", "", `終了コード ${text(run.exitCode)}`));
    if (run.before) { summary.append(el("span", "", "比較元:"), statusBadge(run.before.status)); }
    body.append(summary);
    if (run.reason) body.append(el("p", statusGroup(run.status) === "failure" ? "error-text" : "caption", run.reason));
    body.append(el("p", "caption", `作業ディレクトリ: ${text(run.workingDirectory)} · 時間上限: ${text(run.timeout)}秒`),
      el("p", "caption", `引数: ${run.args?.length ? run.args.join(" · ") : "なし"}`));
    if (run.before) body.append(el("p", "caption", `比較元とのコード: ${{same:"MD5一致",changed:"変更あり",unknown:"未確認"}[run.sourceComparison]}。記録された実行条件: ${run.settingsChanged ? "変更あり" : "一致"}。`));
    body.append(el("p", "caption", `作業コピー内: 読込み ${run.readFiles}ファイル / 書込み ${run.writeFiles}ファイル / 上書き ${run.overwrites}操作`));
    const own = data.operations.filter(op => op.runId === run.id), ownOverwrites = data.overwrites.filter(op => op.runId === run.id);
    const label = el("label", "toggle-label"), external = el("input"); external.type = "checkbox"; label.append(external, document.createTextNode(`外部ファイルの操作も表示 (${own.filter(op => op.scope === "external").length}操作)`));
    const files = el("div"), update = () => {
      const scoped = own.filter(op => external.checked || op.scope !== "external");
      files.replaceChildren(fileRecords("読込みの記録", scoped.filter(op => op.action === "read")), fileRecords("書込み・出力先の開始記録", scoped.filter(op => op.action === "write")));
      const overwritten = ownOverwrites.filter(op => external.checked || op.scope !== "external");
      if (overwritten.length) {
        const block = el("div", "io-header"), list = el("ul", "file-list"); block.append(el("h3", "", "既存ファイルへの上書き"));
        for (const op of overwritten) { const li = el("li"); li.append(el("code", "", op.path), el("span", "file-meta", op.operationId), evidenceDetails(op)); list.append(li); }
        block.append(list); files.append(block);
      }
    };
    external.addEventListener("change", update); update(); body.append(label, files, evidenceDetails(run, "実行条件と比較元の記録"));
    openDetail(run.script, body);
  }
  function render() {
    observers.forEach(observer => observer.disconnect()); observers = [];
    const view = currentView();
    for (const [id, button] of tabButtons) { button.setAttribute("aria-selected", String(id === state.tab)); button.tabIndex = id === state.tab ? 0 : -1; }
    panel.setAttribute("aria-labelledby", `tab-${state.tab}`); resetScope.hidden = state.scope === "all";
    notices.replaceChildren();
    if (data.status === "partial" || data.issues.length) {
      const notice = el("div", "notice", "観測または実行制御が途中までの記録を含みます。 "); notice.append(button("記録の注意を確認", metadata)); notices.append(notice);
    }
    summaryHost.hidden = state.tab === "dependencies";
    summaryHost.replaceChildren(summary(view.runs));
    panel.replaceChildren(state.tab === "dependencies" ? dependencyPanel(view) : executionPanel(view));
  }
  render();
})();
