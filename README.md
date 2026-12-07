# GST INSIGHTS — Modern JavaScript Dashboard

Migrated from R Shiny (`app.R` / `dAsraDB.R`) to a static-first **React + Vite + Tailwind CSS + Plotly.js + Leaflet** web application with pre-compiled JSON datasets and an edge serverless RSS proxy.

## Why This Stack?
- **Instant Load & Zero Cold Starts:** All 17 CSV files and the 4.1 MB 760-district GeoJSON are pre-compiled at build time (`scripts/build-data.mjs`) into compact, lazy-loaded JSON modules (`public/data/*.json`, with a **71.4 KB** simplified 36-state/UT India GeoJSON).
- **No Shiny Server / WebSockets:** Every chart, map, filter, Fiscal Clock, E-Way Bill tile grid, and CSV/PNG/ZIP export runs directly in the browser at 60fps.
- **Edge RSS Proxy:** Live Google News RSS feeds for the **Council Tracker** tab are served through `/api/rss` (`functions/api/rss.js` for Cloudflare Pages or `api/rss.js` for Vercel).

## Local Development

```bash
# 1. Install dependencies (one-time)
npm install

# 2. Pre-compile CSVs & GeoJSON + start dev server
npm run build:data
npm run dev
```

## Production Build

```bash
npm run build
```

Outputs a static bundle to `dist/`.

## Hosting Options (Free / Fast Global CDN)

### Option 1: Cloudflare Pages (Recommended)
1. Push this repository to GitHub/GitLab (or deploy directly via Wrangler).
2. In **Cloudflare Dashboard → Workers & Pages → Create → Pages**:
   - **Build command:** `npm run build`
   - **Build output directory:** `dist`
3. Cloudflare automatically picks up `functions/api/rss.js` for the `/api/rss` endpoint.

### Option 2: Vercel
1. Import the repository in **Vercel**:
   - **Framework Preset:** Vite
   - **Build Command:** `npm run build`
   - **Output Directory:** `dist`
2. Vercel automatically deploys `api/rss.js` as `/api/rss`.

### Option 3: Static-Only Hosting (Netlify / GitHub Pages / S3)
Deploy `dist/` to any static host. All 10 data-driven sections work 100% offline/client-side; only the live **Council Tracker** RSS feeds require a serverless `/api/rss` function.
