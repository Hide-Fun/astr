(() => {
  "use strict";
  const data = JSON.parse(document.getElementById("astr-data").textContent);
  const app = document.getElementById("app");
  const dialog = document.getElementById("detail");
  const detailBody = document.getElementById("detail-body");
  const byId = new Map(data.runs.map(run => [run.id, run]));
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
  const state = { tab: "dependencies", scope: "all", search: "", tablePage: 0, durationPage: 0 };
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
    if (state.scope === "project") return !script.startsWith(".worktrees/");
    return script.startsWith(`${state.scope.slice(5)}/`);
  }
  function currentView() {
    const runs = data.runs.filter(run => inScope(run.script));
    const ids = new Set(runs.map(run => run.id));
    return {
      runs,
      dependencies: data.dependencies.filter(edge => ids.has(edge.from) && ids.has(edge.to)),
      operations: data.operations.filter(op => ids.has(op.runId)),
      overwrites: data.overwrites.filter(op => ids.has(op.runId)),
    };
  }
  function mergeEdges(rows) {
    const pairs = new Map();
    for (const row of rows) {
      const id = JSON.stringify([row.from, row.to]);
      if (!pairs.has(id)) pairs.set(id, { from: row.from, to: row.to, rows: [], files: new Map(), uncertain: false });
      const pair = pairs.get(id);
      pair.rows.push(row);
      pair.files.set(row.fileId, row.path);
      pair.uncertain ||= row.uncertain;
    }
    return [...pairs.values()];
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
      "依存図は、作業コピー内のデータ読込みが正常に戻った操作と、その時点の版候補を結んでいます。同一スクリプト内の読み書きは図に含めません。",
      "線のない処理も独立とは限りません。未観測の入出力や書換えがあるため、版との対応は依存候補です。書込みが失敗・未完了・重複する候補は破線で示します。",
      "図は書込み元ごとの接続です。同じ読込み先が複数の書込み元を持つ場合は再掲します。外部ファイル、未解決パス、図デバイスの開始は各スクリプトの詳細で確認できます。",
      "ファイル数は計上対象APIが正常に戻った、作業コピー内の異なるパス数です。上書きは操作回数です。図デバイスの開始は完成した図ファイルの書込みには数えません。",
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
  for (const [id, label] of [["dependencies", "依存関係"], ["execution", "実行結果"]]) {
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
  if (data.runs.some(run => run.script.startsWith(".worktrees/"))) {
    addScope("project", `プロジェクト本体 (${data.runs.filter(run => !run.script.startsWith(".worktrees/")).length}本)`);
  }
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
  function nodeButton(run) {
    const node = button("", () => runDetail(run), "node");
    node.setAttribute("aria-label", `${run.script}、${labels[run.status]}、${seconds(run.seconds)}。入出力を見る`);
    const meta = el("span", "node-meta"); meta.append(statusBadge(run.status), el("span", "", seconds(run.seconds)));
    node.append(el("span", "node-name", run.script), meta);
    return node;
  }
  function flowGroup(from, edges) {
    const group = el("div", "flow-group"), writer = el("div", "writer"), readers = el("div", "readers");
    const source = nodeButton(byId.get(from));
    writer.append(el("div", "writer-label", "書き出したスクリプト"), source);
    const targets = [];
    for (const edge of edges) {
      const row = el("div", "reader"), target = nodeButton(byId.get(edge.to));
      const mark = button(`${edge.files.size} ファイル →${edge.uncertain ? " 不確か" : ""}`, () => edgeDetail(edge), `edge-button${edge.uncertain ? " uncertain" : ""}`);
      mark.title = [...edge.files.values()].join("\n");
      mark.setAttribute("aria-label", `${byId.get(from).script} から ${byId.get(edge.to).script}、${edge.files.size}ファイルの根拠`);
      row.append(mark, target); readers.append(row); targets.push({ target, uncertain: edge.uncertain });
    }
    const ns = "http://www.w3.org/2000/svg", svg = document.createElementNS(ns, "svg");
    svg.setAttribute("aria-hidden", "true");
    const serial = graphSerial++;
    const draw = () => {
      if (!group.isConnected) return;
      svg.replaceChildren();
      const bounds = group.getBoundingClientRect(), start = source.getBoundingClientRect();
      const compact = window.matchMedia("(max-width: 900px)").matches;
      const sx = compact ? start.left - bounds.left + 17 : start.right - bounds.left;
      const sy = compact ? start.bottom - bounds.top : start.top - bounds.top + start.height / 2;
      targets.forEach(({ target, uncertain }, index) => {
        const end = target.getBoundingClientRect(), tx = end.left - bounds.left - 4, ty = end.top - bounds.top + end.height / 2;
        const marker = document.createElementNS(ns, "marker"), arrow = document.createElementNS(ns, "path");
        marker.id = `arrow-${serial}-${index}`;
        for (const [key, value] of Object.entries({ markerWidth: 7, markerHeight: 7, refX: 6, refY: 3.5, orient: "auto" })) marker.setAttribute(key, value);
        arrow.setAttribute("d", "M0,0 L7,3.5 L0,7"); arrow.setAttribute("fill", uncertain ? "#aa8954" : "#75998b"); marker.append(arrow); svg.append(marker);
        const line = document.createElementNS(ns, "path"), mid = (sx + tx) / 2;
        line.setAttribute("d", compact ? `M${sx},${sy} V${ty} H${tx}` : `M${sx},${sy} C${mid},${sy} ${mid},${ty} ${tx},${ty}`);
        line.setAttribute("fill", "none"); line.setAttribute("stroke", uncertain ? "#aa8954" : "#75998b"); line.setAttribute("stroke-width", "1.5");
        if (uncertain) line.setAttribute("stroke-dasharray", "5 4");
        line.setAttribute("marker-end", `url(#${marker.id})`); svg.append(line);
      });
    };
    group.append(svg, writer, readers);
    const observer = new ResizeObserver(draw); observer.observe(group); observers.push(observer);
    requestAnimationFrame(draw);
    return group;
  }
  function dependencyPanel(view) {
    const container = el("div"), graph = section("観測されたデータの受け渡し", view.dependencies);
    const edges = mergeEdges(view.dependencies), connected = new Set(edges.flatMap(edge => [edge.from, edge.to]));
    const meta = el("div", "graph-meta");
    meta.append(el("span", "", `${edges.length} 接続`), el("span", "", `${new Set(view.dependencies.map(edge => edge.fileId)).size} ファイル`), el("span", "", "書込み → 読込み"));
    graph.append(meta);
    for (const from of new Set(edges.map(edge => edge.from))) graph.append(flowGroup(from, edges.filter(edge => edge.from === from)));
    if (!edges.length) graph.append(el("p", "empty", "この範囲内では、別スクリプト間のデータ受け渡しを観測していません。"));
    graph.append(el("p", "caption", "線は、観測されたR APIの順序とファイルの版に基づく依存候補です。表示範囲内の接続だけを示します。未観測の入出力があるため、線のない処理も独立とは限りません。"));
    const isolated = view.runs.filter(run => !connected.has(run.id));
    const unlinked = section("この図で接続が観測されなかったスクリプト", isolated), list = el("div", "unlinked");
    for (const run of isolated) { const item = button("", () => runDetail(run)); item.append(el("code", "", run.script), statusBadge(run.status)); list.append(item); }
    unlinked.append(list);
    if (!isolated.length) unlinked.append(el("p", "empty", view.runs.length ? "表示範囲の全スクリプトに接続があります。" : "実行記録がありません。"));
    container.append(graph, unlinked);
    return container;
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
      if (records.some(op => !op.counted)) meta.append(el("span", "", "図デバイスの開始（書込み数に含めない）"));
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
      files.replaceChildren(fileRecords("読込みの記録", scoped.filter(op => op.action === "read")), fileRecords("書込み・図デバイスの記録", scoped.filter(op => op.action === "write")));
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
  function edgeDetail(edge) {
    const body = el("div"), route = el("div", "path-route"), list = el("ul", "file-list");
    route.append(el("code", "", byId.get(edge.from).script), el("span", "", "↓"), el("code", "", byId.get(edge.to).script));
    body.append(route, el("p", "caption", "読込み操作に記録された版候補から、書込み操作へたどった接続です。未観測の書換えや別名によるアクセスを除外できる確定的な系譜ではありません。"));
    for (const [fileId, path] of edge.files) {
      const item = el("li"), rows = edge.rows.filter(row => row.fileId === fileId);
      item.append(el("code", "", path));
      if (rows.some(row => row.uncertain)) item.append(el("p", "caption", "書込みが失敗・未完了・重複する、不確かな版の候補を含みます。"));
      const detail = el("details"); detail.append(el("summary", "", "観測IDと版"));
      for (const row of rows) {
        const evidence = el("div", "evidence"); evidence.append(el("code", "", `書込み: ${row.writeOperation} (${row.writeStatus})`), el("code", "", `読込み: ${row.readOperation}`), el("code", "", `版: ${row.versionId} (${row.versionStatus})`)); detail.append(evidence);
      }
      item.append(detail); list.append(item);
    }
    body.append(list); openDetail("依存関係の根拠", body);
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
    summaryHost.replaceChildren(summary(view.runs));
    panel.replaceChildren(state.tab === "dependencies" ? dependencyPanel(view) : executionPanel(view));
  }
  render();
})();
