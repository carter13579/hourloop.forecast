const state = {
  file: null,
  lastForecastCsv: null,
  lastForecastFileName: "sales_forecast.csv"
};

const elements = {
  fileInput: document.getElementById("fileInput"),
  dropzone: document.getElementById("dropzone"),
  pickFileButton: document.getElementById("pickFileButton"),
  selectedFileText: document.getElementById("selectedFileText"),
  previewButton: document.getElementById("previewButton"),
  forecastButton: document.getElementById("forecastButton"),
  downloadButton: document.getElementById("downloadButton"),
  forecastDays: document.getElementById("forecastDays"),
  messagePanel: document.getElementById("messagePanel"),
  messageBox: document.getElementById("messageBox"),
  previewPanel: document.getElementById("previewPanel"),
  previewMeta: document.getElementById("previewMeta"),
  previewTable: document.getElementById("previewTable"),
  resultPanel: document.getElementById("resultPanel"),
  resultMeta: document.getElementById("resultMeta"),
  resultTable: document.getElementById("resultTable"),
  forecastChart: document.getElementById("forecastChart")
};

function setSelectedFile(file) {
  state.file = file || null;
  elements.selectedFileText.textContent = file
    ? `已選擇：${file.name}`
    : "尚未選擇檔案";
}

function isAllowedFile(file) {
  return /\.(xlsx|xls|csv)$/i.test(file.name);
}

function showMessage(type, summary, details = []) {
  elements.messagePanel.classList.remove("hidden");
  elements.messageBox.className = type === "error" ? "is-error" : "is-success";

  const listHtml = details.length
    ? `<ul>${details.map((item) => `<li>${escapeHtml(item)}</li>`).join("")}</ul>`
    : "";

  elements.messageBox.innerHTML = `
    <h3>${escapeHtml(summary)}</h3>
    ${listHtml}
  `;
}

function escapeHtml(text) {
  return String(text)
    .replaceAll("&", "&amp;")
    .replaceAll("<", "&lt;")
    .replaceAll(">", "&gt;")
    .replaceAll('"', "&quot;")
    .replaceAll("'", "&#39;");
}

function buildTable(table, rows) {
  if (!rows || !rows.length) {
    table.innerHTML = "<tr><td>沒有資料</td></tr>";
    return;
  }

  const columns = Object.keys(rows[0]);
  table.innerHTML = `
    <thead>
      <tr>${columns.map((col) => `<th>${escapeHtml(col)}</th>`).join("")}</tr>
    </thead>
    <tbody>
      ${rows
        .map(
          (row) => `
            <tr>
              ${columns.map((col) => `<td>${escapeHtml(row[col] ?? "")}</td>`).join("")}
            </tr>
          `
        )
        .join("")}
    </tbody>
  `;
}

function collectAdjustments() {
  const adjustments = [];
  for (let i = 0; i < 3; i += 1) {
    const startDate = document.querySelector(`[data-adjustment-start-date="${i}"]`).value;
    const endDate = document.querySelector(`[data-adjustment-end-date="${i}"]`).value;
    const multiplier = document.querySelector(`[data-adjustment-multiplier="${i}"]`).value;
    adjustments.push({ startDate, endDate, multiplier });
  }
  return adjustments;
}

function buildFormData(includeForecastSettings) {
  const formData = new FormData();
  formData.append("file", state.file);
  if (includeForecastSettings) {
    formData.append("forecastDays", elements.forecastDays.value);
    formData.append("adjustments", JSON.stringify(collectAdjustments()));
  }
  return formData;
}

async function callApi(url, formData) {
  const response = await fetch(url, {
    method: "POST",
    body: formData
  });
  const data = await response.json();
  if (!response.ok || !data.ok) {
    throw data;
  }
  return data;
}

function renderChart(rows) {
  const svg = elements.forecastChart;
  const width = 900;
  const height = 320;
  const padding = { top: 20, right: 20, bottom: 40, left: 56 };

  if (!rows.length) {
    svg.innerHTML = "";
    return;
  }

  const values = rows.map((row) => Number(row.Forecast));
  const minValue = Math.min(...values);
  const maxValue = Math.max(...values);
  const valueSpan = maxValue - minValue || 1;

  const xFor = (index) =>
    padding.left + (index * (width - padding.left - padding.right)) / Math.max(rows.length - 1, 1);
  const yFor = (value) =>
    height - padding.bottom - ((value - minValue) / valueSpan) * (height - padding.top - padding.bottom);

  const path = rows
    .map((row, index) => `${index === 0 ? "M" : "L"} ${xFor(index).toFixed(2)} ${yFor(Number(row.Forecast)).toFixed(2)}`)
    .join(" ");

  const yTicks = Array.from({ length: 4 }, (_, i) => minValue + (valueSpan * i) / 3);
  const yTickMarkup = yTicks
    .map((tick) => {
      const y = yFor(tick);
      return `
        <line class="chart-axis" x1="${padding.left}" y1="${y}" x2="${width - padding.right}" y2="${y}"></line>
        <text class="chart-label" x="10" y="${y + 4}">${Math.round(tick).toLocaleString()}</text>
      `;
    })
    .join("");

  const xLabels = rows
    .map((row, index) => {
      if (rows.length > 8 && index % Math.ceil(rows.length / 6) !== 0 && index !== rows.length - 1) {
        return "";
      }
      const x = xFor(index);
      return `<text class="chart-label" x="${x}" y="${height - 12}" text-anchor="middle">${escapeHtml(
        row.Date.slice(5)
      )}</text>`;
    })
    .join("");

  const points = rows
    .map((row, index) => {
      const x = xFor(index);
      const y = yFor(Number(row.Forecast));
      return `<circle class="chart-point" cx="${x}" cy="${y}" r="4"></circle>`;
    })
    .join("");

  svg.innerHTML = `
    ${yTickMarkup}
    <line class="chart-axis" x1="${padding.left}" y1="${height - padding.bottom}" x2="${width - padding.right}" y2="${height - padding.bottom}"></line>
    <path class="chart-line" d="${path}"></path>
    ${points}
    ${xLabels}
  `;
}

function resetAdjustmentInputs() {
  document.querySelectorAll("[data-adjustment-start-date]").forEach((el) => {
    el.value = "";
  });
  document.querySelectorAll("[data-adjustment-end-date]").forEach((el) => {
    el.value = "";
  });
  document.querySelectorAll("[data-adjustment-multiplier]").forEach((el) => {
    el.value = "";
  });
}

async function handlePreview() {
  if (!state.file) {
    showMessage("error", "請先選擇檔案", ["支援格式：.xlsx、.xls、.csv"]);
    return;
  }

  try {
    const data = await callApi("/api/preview", buildFormData(false));
    showMessage("success", data.summary, ["欄位檢查通過，可進行預測"]);
    elements.previewPanel.classList.remove("hidden");
    elements.previewMeta.textContent = `資料區間：${data.dataRange.start} 到 ${data.dataRange.end}，有效筆數 ${data.dataRange.rowCount}`;
    buildTable(elements.previewTable, data.previewRows);
  } catch (error) {
    showMessage("error", error.summary || "檔案檢查失敗", error.details || []);
    elements.previewPanel.classList.add("hidden");
  }
}

async function handleForecast() {
  if (!state.file) {
    showMessage("error", "請先選擇檔案", ["支援格式：.xlsx、.xls、.csv"]);
    return;
  }

  try {
    const data = await callApi("/api/forecast", buildFormData(true));
    showMessage("success", data.summary, [
      `模型：${data.modelInfo.label}`,
      "特殊調整為單次使用，已在本次預測後清除"
    ]);

    elements.previewPanel.classList.remove("hidden");
    buildTable(elements.previewTable, data.previewRows);

    elements.resultPanel.classList.remove("hidden");
    elements.resultMeta.textContent = `模型：${data.modelInfo.label}。${data.adjustmentsApplied.length ? `已套用 ${data.adjustmentsApplied.length} 組區間調整。` : "未套用特殊調整。"}`;
    buildTable(elements.resultTable, data.forecastRows);
    renderChart(data.forecastRows);

    state.lastForecastCsv = data.download.csv;
    state.lastForecastFileName = data.download.fileName || "sales_forecast.csv";
    elements.downloadButton.disabled = false;
    resetAdjustmentInputs();
  } catch (error) {
    showMessage("error", error.summary || "預測失敗", error.details || []);
    elements.resultPanel.classList.add("hidden");
    state.lastForecastCsv = null;
    state.lastForecastFileName = "sales_forecast.csv";
    elements.downloadButton.disabled = true;
  }
}

function handleDownload() {
  if (!state.lastForecastCsv) {
    return;
  }
  const blob = new Blob([state.lastForecastCsv], { type: "text/csv;charset=utf-8;" });
  const url = URL.createObjectURL(blob);
  const link = document.createElement("a");
  link.href = url;
  link.download = state.lastForecastFileName || "sales_forecast.csv";
  document.body.appendChild(link);
  link.click();
  link.remove();
  URL.revokeObjectURL(url);
}

elements.pickFileButton.addEventListener("click", () => elements.fileInput.click());
elements.fileInput.addEventListener("change", (event) => {
  const file = event.target.files[0];
  if (!file) {
    return;
  }
  if (!isAllowedFile(file)) {
    setSelectedFile(null);
    showMessage("error", "輸入的檔案不合規範", ["僅支援 .xlsx、.xls、.csv"]);
    return;
  }
  setSelectedFile(file);
});

elements.dropzone.addEventListener("dragover", (event) => {
  event.preventDefault();
  elements.dropzone.classList.add("is-dragover");
});
elements.dropzone.addEventListener("dragleave", () => {
  elements.dropzone.classList.remove("is-dragover");
});
elements.dropzone.addEventListener("drop", (event) => {
  event.preventDefault();
  elements.dropzone.classList.remove("is-dragover");
  const file = event.dataTransfer.files[0];
  if (!file) {
    return;
  }
  if (!isAllowedFile(file)) {
    showMessage("error", "輸入的檔案不合規範", ["僅支援 .xlsx、.xls、.csv"]);
    return;
  }
  setSelectedFile(file);
});
elements.dropzone.addEventListener("click", () => elements.fileInput.click());

elements.previewButton.addEventListener("click", handlePreview);
elements.forecastButton.addEventListener("click", handleForecast);
elements.downloadButton.addEventListener("click", handleDownload);
