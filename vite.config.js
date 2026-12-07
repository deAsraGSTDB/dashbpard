import { defineConfig } from 'vite';
import react from '@vitejs/plugin-react';
import tailwindcss from '@tailwindcss/vite';

// Local dev middleware for /api/rss so Council Tracker live feeds work in `npm run dev`
function localRssPlugin() {
  return {
    name: 'local-rss-proxy',
    configureServer(server) {
      server.middlewares.use('/api/rss', async (req, res) => {
        try {
          const urlObj = new URL(req.url, 'http://localhost');
          const q = urlObj.searchParams.get('q') || 'GST India news update';
          const limit = Math.min(Number(urlObj.searchParams.get('limit') || 10), 25);
          const rssUrl = `https://news.google.com/rss/search?q=${encodeURIComponent(q)}&hl=en-IN&gl=IN&ceid=IN:en`;
          const upstream = await fetch(rssUrl, { headers: { 'User-Agent': 'GSTInsights/1.0' } });
          if (!upstream.ok) {
            res.statusCode = 502;
            res.setHeader('Content-Type', 'application/json');
            res.end(JSON.stringify({ items: [], error: `Upstream HTTP ${upstream.status}` }));
            return;
          }
          const xml = await upstream.text();
          const items = parseRssXml(xml, limit);
          res.setHeader('Content-Type', 'application/json');
          res.end(JSON.stringify({ items }));
        } catch (err) {
          res.statusCode = 500;
          res.setHeader('Content-Type', 'application/json');
          res.end(JSON.stringify({ items: [], error: err.message }));
        }
      });
    },
  };
}

function parseRssXml(xml, limit) {
  const items = [];
  const itemRegex = /<item>([\s\S]*?)<\/item>/gi;
  let match;
  while ((match = itemRegex.exec(xml)) !== null) {
    const block = match[1];
    const title = decodeEntities(extractTag(block, 'title'));
    const link = decodeEntities(extractTag(block, 'link'));
    const pubDateRaw = extractTag(block, 'pubDate');
    const parsed = pubDateRaw ? new Date(pubDateRaw) : null;
    const date = parsed && !Number.isNaN(parsed.getTime()) ? parsed.toISOString().slice(0, 10) : '';
    if (title && link) items.push({ title, link, date, ts: parsed ? parsed.getTime() : 0 });
  }
  items.sort((a, b) => b.ts - a.ts);
  return items.slice(0, limit).map(({ title, link, date }) => ({ title, link, date }));
}

function extractTag(xml, tag) {
  const m = xml.match(new RegExp(`<${tag}[^>]*>(?:<!\\[CDATA\\[)?([\\s\\S]*?)(?:\\]\\]>)?<\\/${tag}>`, 'i'));
  return m ? m[1].trim() : '';
}

function decodeEntities(str) {
  return str
    .replace(/&amp;/g, '&')
    .replace(/&lt;/g, '<')
    .replace(/&gt;/g, '>')
    .replace(/&quot;/g, '"')
    .replace(/&#39;/g, "'");
}

export default defineConfig({
  plugins: [react(), tailwindcss(), localRssPlugin()],
  build: {
    outDir: 'dist',
    chunkSizeWarningLimit: 5000,
    rollupOptions: {
      output: {
        manualChunks: {
          leaflet: ['leaflet'],
          jszip: ['jszip'],
        },
      },
    },
  },
});
