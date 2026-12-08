// Keeps Jump! on this device so solo runs play with no connection.
// Registered as /sw.js?v=<build>: a new deploy is a new worker that caches
// the new build.
//
// Pages: network first, the cached app when offline. Assets: from the
// cache (they're versioned). The API and room sockets aren't touched.

var BUILD = (self.location.search.match(/[?&]v=([^&]+)/) || [])[1] || "dev";
var CACHE = "jumpy";
var FONTS = /^https:\/\/fonts\.(googleapis|gstatic)\.com\//;

var APP = ["/", "/assets/app.css?v=" + BUILD, "/assets/main.js?v=" + BUILD,
  "/assets/icon.svg", "/assets/icon-180.png", "/assets/icon-192.png", "/assets/icon-512.png",
  "/assets/icon-maskable-512.png", "/assets/manifest.webmanifest?v=" + BUILD, "/apple-touch-icon.png"];

self.addEventListener("install", function (e) {
  e.waitUntil(
    caches.open(CACHE)
      .then(function (c) { return c.addAll(APP.map(function (u) { return new Request(u, { cache: "reload" }); })); })
      .then(function () { return self.skipWaiting(); })
  );
});

// Drop other builds' files.
self.addEventListener("activate", function (e) {
  e.waitUntil(
    caches.open(CACHE).then(function (c) {
      return c.keys().then(function (reqs) {
        return Promise.all(reqs.map(function (r) {
          var v = new URL(r.url).searchParams.get("v");
          return v && v !== BUILD ? c.delete(r) : null;
        }));
      });
    }).then(function () { return self.clients.claim(); })
  );
});

self.addEventListener("fetch", function (e) {
  var req = e.request;
  if (req.method !== "GET") return;
  var url = new URL(req.url);

  // Every page is the same app: the newest copy is the offline page.
  if (req.mode === "navigate" && url.origin === self.location.origin) {
    e.respondWith(
      fetch(req).then(function (res) {
        if (res.ok) {
          var copy = res.clone();
          caches.open(CACHE).then(function (c) { c.put("/", copy); });
        }
        return res;
      }).catch(function () {
        return caches.match("/").then(function (hit) { return hit || Response.error(); });
      })
    );
    return;
  }

  var asset = url.origin === self.location.origin && (url.pathname.indexOf("/assets/") === 0 || url.pathname === "/apple-touch-icon.png");
  if (asset || FONTS.test(req.url)) {
    e.respondWith(
      caches.match(req).then(function (hit) {
        if (hit) return hit;
        return fetch(req).then(function (res) {
          if (res.ok || res.type === "opaque") {
            var copy = res.clone();
            caches.open(CACHE).then(function (c) { c.put(req, copy); });
          }
          return res;
        });
      })
    );
  }
});
