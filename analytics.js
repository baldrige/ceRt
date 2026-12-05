// Google Analytics (GA4) for supremecourt.report.
//
// Loaded on every page via a single line in <head>:
//     <script async src='/analytics.js'></script>
//
// Keeping the whole gtag bootstrap (and the Measurement ID) in this one file
// means any later change -- a new stream, consent mode, IP handling -- is a
// one-file edit that needs NO page re-render. The root-absolute src resolves
// from both the site root and /cases/ pages (custom domain served at root).
(function () {
  var ID = 'G-R7NQL34H3X';
  var s = document.createElement('script');
  s.async = true;
  s.src = 'https://www.googletagmanager.com/gtag/js?id=' + ID;
  document.head.appendChild(s);
  window.dataLayer = window.dataLayer || [];
  function gtag() { dataLayer.push(arguments); }
  window.gtag = gtag;
  gtag('js', new Date());
  gtag('config', ID);

  // Lazy-load the Saved Cases watchlist helper on case pages (including the
  // 55k+ already-rendered back-catalog pages) or whenever the reader has saved
  // cases locally, without forcing a sitewide backfill re-render.
  try {
    var path = (window.location && window.location.pathname) || '';
    var onCase = /^\/cases\/\d{2}(?:-\d{1,5}|[AOM]\d{1,5})\.html$/i.test(path);
    var hasSaved = false;
    try { hasSaved = !!window.localStorage.getItem('scr_watchlist_v1'); } catch (_) {}
    if ((onCase || hasSaved) && !window.__scrWatchLoaded &&
        !document.querySelector('script[src="/watch.js"]')) {
      var w = document.createElement('script');
      w.defer = true;
      w.src = '/watch.js';
      document.head.appendChild(w);
    }
  } catch (_) {}
})();
