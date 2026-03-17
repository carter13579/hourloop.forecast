# 卡特的sales預測

可公開部署的 sales 預測網站，前端提供檔案上傳、資料檢查、預測結果表格與折線圖；後端以 Node.js 接 Rscript，沿用既有的 sales 預測邏輯。

## 啟動方式

在這個資料夾執行：

```bash
npm start
```

啟動後開啟：

```text
http://localhost:3300
```

如果是第一次下載 repo，先安裝 Node 依賴：

```bash
npm install
```

## 公開部署

這個專案現在已整理成可部署版本，重點如下：

- 服務會讀取 `PORT`
- 服務綁定 `0.0.0.0`
- 提供健康檢查路徑：`/health`
- 內含 `Dockerfile`
- 內含 `render.yaml`

### 通用 Docker 部署

```bash
docker build -t carter-sales-forecast .
docker run -p 3000:3000 carter-sales-forecast
```

部署後網址會是你的雲端主機網域，例如：

```text
https://your-domain.example.com
```

### Render 部署

1. 把這個資料夾推到 GitHub
2. 在 Render 建立新 Web Service
3. 直接使用 repo 內的 `render.yaml`
4. 部署完成後會得到公開網址

## GitHub 上傳建議

建議上傳到 GitHub 的內容：

- `public/`
- `r/`
- `server.js`
- `package.json`
- `package-lock.json`
- `Dockerfile`
- `render.yaml`
- `.gitignore`
- `README.md`

不需要上傳的內容：

- `node_modules/`
- 本機暫存檔
- `.env`

### 可調整環境變數

- `PORT`
- `HOST`
- `MAX_UPLOAD_MB`
- `RSCRIPT_BIN`

## 功能

- 支援 `.xlsx`、`.xls`、`.csv`
- Excel 固定讀第一個 Sheet
- 上傳後先檢查欄位並顯示前五筆預覽
- 可輸入預測天數
- 可設定 3 組單次特殊調整日期與乘數
- 顯示預測表格與折線圖
- 可下載 CSV
- 可公開部署到支援 Docker 的雲端平台

## 預測邏輯

後端直接沿用既有 R 邏輯：

- `trim` 欄位名稱
- 抓 `Date` 與 `Order Sales(Amazon SC)`
- `Date -> as.Date()`
- `Order Sales(Amazon SC) -> as.numeric()`
- 補齊日頻
- `zoo::na.approx(rule = 2)`
- `forecast::ets(..., model = "AAA")`

## 專案結構

```text
sales-forecast-webapp/
├── public/
├── r/
├── server.js
├── package.json
├── Dockerfile
└── render.yaml
```
