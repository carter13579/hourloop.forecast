const express = require("express");
const multer = require("multer");
const path = require("path");
const fs = require("fs");
const os = require("os");
const { spawn } = require("child_process");

const app = express();
const port = Number(process.env.PORT || 3300);
const host = process.env.HOST || "0.0.0.0";
const maxUploadSizeMb = Number(process.env.MAX_UPLOAD_MB || 15);
const rscriptBin = process.env.RSCRIPT_BIN || "Rscript";

const rootDir = __dirname;
const uploadDir = path.join(os.tmpdir(), "carter-sales-uploads");
fs.mkdirSync(uploadDir, { recursive: true });

app.disable("x-powered-by");

const storage = multer.diskStorage({
  destination: (_req, _file, cb) => {
    cb(null, uploadDir);
  },
  filename: (_req, file, cb) => {
    const ext = path.extname(file.originalname || "").toLowerCase();
    const safeExt = ext || ".tmp";
    cb(null, `upload-${Date.now()}-${Math.random().toString(36).slice(2)}${safeExt}`);
  }
});

const upload = multer({
  storage,
  limits: {
    fileSize: maxUploadSizeMb * 1024 * 1024
  }
});

app.use(express.static(path.join(rootDir, "public")));

app.get("/health", (_req, res) => {
  res.json({
    ok: true,
    service: "carter-sales-forecast-webapp"
  });
});

function cleanupFiles(paths) {
  for (const filePath of paths) {
    if (!filePath) {
      continue;
    }
    try {
      fs.unlinkSync(filePath);
    } catch (error) {
      // Ignore cleanup errors.
    }
  }
}

function runRService({ mode, filePath, originalName, forecastDays, adjustments }) {
  return new Promise((resolve, reject) => {
    const outputPath = path.join(
      os.tmpdir(),
      `carter-sales-output-${Date.now()}-${Math.random().toString(36).slice(2)}.json`
    );

    const args = [
      path.join(rootDir, "r", "forecast_service.R"),
      mode,
      filePath,
      originalName || "",
      String(forecastDays || ""),
      JSON.stringify(adjustments || []),
      outputPath
    ];

    const child = spawn(rscriptBin, args, {
      cwd: rootDir
    });

    let stderr = "";
    child.stderr.on("data", (chunk) => {
      stderr += chunk.toString();
    });

    child.on("close", (code) => {
      try {
        const raw = fs.readFileSync(outputPath, "utf8");
        const parsed = JSON.parse(raw);
        cleanupFiles([outputPath]);
        if (code === 0) {
          resolve(parsed);
        } else {
          reject({
            status: 400,
            body: parsed
          });
        }
      } catch (error) {
        cleanupFiles([outputPath]);
        reject({
          status: 500,
          body: {
            ok: false,
            errorType: "server_error",
            summary: "後端處理失敗",
            details: [stderr || error.message]
          }
        });
      }
    });
  });
}

function ensureUpload(req, res) {
  if (!req.file) {
    res.status(400).json({
      ok: false,
      errorType: "file_missing",
      summary: "請先上傳檔案",
      details: ["支援格式：.xlsx、.xls、.csv"]
    });
    return false;
  }
  return true;
}

app.post("/api/preview", upload.single("file"), async (req, res) => {
  if (!ensureUpload(req, res)) {
    return;
  }

  try {
    const result = await runRService({
      mode: "preview",
      filePath: req.file.path,
      originalName: req.file.originalname,
      forecastDays: 0,
      adjustments: []
    });
    res.json(result);
  } catch (error) {
    res.status(error.status || 500).json(error.body);
  } finally {
    cleanupFiles([req.file.path]);
  }
});

app.post("/api/forecast", upload.single("file"), async (req, res) => {
  if (!ensureUpload(req, res)) {
    return;
  }

  let adjustments = [];
  try {
    adjustments = JSON.parse(req.body.adjustments || "[]");
  } catch (error) {
    cleanupFiles([req.file.path]);
    return res.status(400).json({
      ok: false,
      errorType: "adjustment_parse_error",
      summary: "特殊調整設定格式錯誤",
      details: ["請重新輸入調整日期與乘數"]
    });
  }

  try {
    const result = await runRService({
      mode: "forecast",
      filePath: req.file.path,
      originalName: req.file.originalname,
      forecastDays: req.body.forecastDays,
      adjustments
    });
    res.json(result);
  } catch (error) {
    res.status(error.status || 500).json(error.body);
  } finally {
    cleanupFiles([req.file.path]);
  }
});

const server = app.listen(port, host, () => {
  console.log(`卡特的sales預測 web app is running at http://${host}:${port}`);
});

process.on("SIGINT", () => {
  server.close(() => process.exit(0));
});

process.on("SIGTERM", () => {
  server.close(() => process.exit(0));
});
