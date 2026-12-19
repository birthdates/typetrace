const exprInput = document.getElementById("exprInput");
const runBtn = document.getElementById("runBtn");
const statusBadge = document.getElementById("statusBadge");
const resultCard = document.getElementById("resultCard");
const resultLabel = document.getElementById("resultLabel");
const resultValue = document.getElementById("resultValue");
const resultMeta = document.getElementById("resultMeta");
const traceList = document.getElementById("traceList");
const inspectorRule = document.getElementById("inspectorRule");
const inspectorBody = document.getElementById("inspectorBody");
const stepCounter = document.getElementById("stepCounter");
const prevBtn = document.getElementById("prevBtn");
const nextBtn = document.getElementById("nextBtn");
const playBtn = document.getElementById("playBtn");

let steps = [];
let activeIdx = -1;
let playTimer = null;

function ruleClass(rule, isErr) {
  if (isErr || rule.startsWith("ERR")) return "err";
  if (rule === "UNIFY") return "unify";
  if (rule === "GEN" || rule === "INST") return "gen";
  return "";
}

function escapeHtml(s) {
  return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
}

function renderTrace() {
  if (!steps.length) {
    traceList.innerHTML = `<div class="empty-state">No trace steps recorded.</div>`;
    stepCounter.textContent = "0 / 0";
    return;
  }
  traceList.innerHTML = steps.map((s, idx) => {
    const indent = Math.min(s.depth * 14, 140);
    const cls = ["trace-item", idx === activeIdx ? "active" : "", s.isError ? "error" : ""].join(" ");
    const rCls = ruleClass(s.rule, s.isError);
    return `<div class="${cls}" data-idx="${idx}" style="padding-left:${10 + indent}px">
      <span class="trace-idx">${s.index}</span>
      <span class="rule-badge ${rCls}">${escapeHtml(s.rule)}</span>
      <span class="trace-msg">${escapeHtml(s.message)}</span>
    </div>`;
  }).join("");

  traceList.querySelectorAll(".trace-item").forEach((el) => {
    el.addEventListener("click", () => selectStep(Number(el.dataset.idx)));
  });

  stepCounter.textContent = `${activeIdx + 1} / ${steps.length}`;
}

function renderInspector(step) {
  if (!step) {
    inspectorRule.textContent = "—";
    inspectorRule.className = "rule-badge";
    inspectorBody.innerHTML = `<div class="empty-state">Select a step to inspect.</div>`;
    return;
  }
  inspectorRule.textContent = step.rule;
  inspectorRule.className = `rule-badge ${ruleClass(step.rule, step.isError)}`;

  const eqHtml = step.equation
    ? `<div class="insp-section"><div class="insp-title">Unification Equation</div>
         <div class="code-box">${escapeHtml(step.equation.lhs)} &nbsp;~&nbsp; ${escapeHtml(step.equation.rhs)}</div></div>`
    : "";

  const tyHtml = step.type
    ? `<div class="insp-section"><div class="insp-title">Type Snapshot</div>
         <div class="code-box">${escapeHtml(step.type)}</div></div>`
    : "";

  const substRows = (step.subst || []).map(
    (p) => `<tr><td>${escapeHtml(p.k)}</td><td>${escapeHtml(p.v)}</td></tr>`
  ).join("");
  const substHtml = `<div class="insp-section"><div class="insp-title">Substitution σ</div>
    ${substRows ? `<table class="kv-table">${substRows}</table>` : `<div class="code-box">∅ (empty)</div>`}</div>`;

  const envRows = (step.env || []).map(
    (p) => `<tr><td>${escapeHtml(p.k)}</td><td>${escapeHtml(p.v)}</td></tr>`
  ).join("");
  const envHtml = `<div class="insp-section"><div class="insp-title">Environment Γ (top bindings)</div>
    ${envRows ? `<table class="kv-table">${envRows}</table>` : `<div class="code-box">∅</div>`}</div>`;

  inspectorBody.innerHTML = `
    <div class="insp-section">
      <div class="insp-title">Focused Expression</div>
      <div class="code-box">${escapeHtml(step.expr)}</div>
    </div>
    <div class="insp-section">
      <div class="insp-title">Rule Explanation</div>
      <div class="code-box">${escapeHtml(step.message)}</div>
    </div>
    ${eqHtml}${tyHtml}${substHtml}${envHtml}
  `;
}

function selectStep(idx) {
  if (!steps.length) return;
  activeIdx = Math.max(0, Math.min(steps.length - 1, idx));
  renderTrace();
  renderInspector(steps[activeIdx]);
  const el = traceList.querySelector(`.trace-item[data-idx="${activeIdx}"]`);
  if (el) el.scrollIntoView({ block: "nearest" });
}

async function runInference() {
  stopPlay();
  const expr = exprInput.value.trim();
  if (!expr) return;
  statusBadge.textContent = "Inferring...";
  statusBadge.className = "status-badge idle";

  try {
    const resp = await fetch("/api/infer", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ expr }),
    });
    const data = await resp.json();
    steps = data.steps || [];
    resultCard.classList.remove("hidden", "ok", "err");

    if (data.ok) {
      statusBadge.textContent = "OK";
      statusBadge.className = "status-badge ok";
      resultCard.classList.add("ok");
      resultLabel.textContent = "Inferred Type";
      resultValue.textContent = data.type || "";
      resultMeta.textContent = `${steps.length} trace steps · ${data.freshCount} fresh type vars`;
    } else {
      statusBadge.textContent = "Error";
      statusBadge.className = "status-badge err";
      resultCard.classList.add("err");
      resultLabel.textContent = "Type Error";
      resultValue.textContent = data.error || "Unknown error";
      resultMeta.textContent = `${steps.length} trace steps recorded`;
    }

    if (steps.length) selectStep(0);
    else { activeIdx = -1; renderTrace(); renderInspector(null); }
  } catch (err) {
    statusBadge.textContent = "Failed";
    statusBadge.className = "status-badge err";
    resultCard.classList.remove("hidden", "ok");
    resultCard.classList.add("err");
    resultLabel.textContent = "Request Error";
    resultValue.textContent = err.message;
  }
}

function stopPlay() {
  if (playTimer) { clearInterval(playTimer); playTimer = null; }
  playBtn.innerHTML = "&#9654;";
}

runBtn.addEventListener("click", runInference);
prevBtn.addEventListener("click", () => { stopPlay(); selectStep(activeIdx - 1); });
nextBtn.addEventListener("click", () => { stopPlay(); selectStep(activeIdx + 1); });
playBtn.addEventListener("click", () => {
  if (playTimer) { stopPlay(); return; }
  if (!steps.length) return;
  if (activeIdx >= steps.length - 1) activeIdx = -1;
  playBtn.innerHTML = "&#10074;&#10074;";
  playTimer = setInterval(() => {
    if (activeIdx >= steps.length - 1) { stopPlay(); return; }
    selectStep(activeIdx + 1);
  }, 450);
});

document.querySelectorAll(".preset").forEach((btn) => {
  btn.addEventListener("click", () => {
    exprInput.value = btn.dataset.expr;
    runInference();
  });
});

runInference();
