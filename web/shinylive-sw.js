// The earlier version of this site ran R in the browser and installed a
// service worker at this address, which keeps old files in returning visitors'
// browsers. This replacement removes it and its saved files. Keep it published.
self.addEventListener('install', function () { self.skipWaiting(); });
self.addEventListener('activate', function (e) {
  e.waitUntil((async function () {
    // Only its own: storage is shared by every site at this address.
    for (const k of await caches.keys())
      if (k.includes('shinyliveServiceworker')) await caches.delete(k);
    await self.registration.unregister();
    for (const c of await self.clients.matchAll({ type: 'window' })) c.navigate(c.url);
  })());
});
