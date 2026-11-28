/*
 * coi-sw.js : rend le site "cross-origin isolated" (en-têtes COOP/COEP)
 * ======================================================================
 *
 * Le package R `dagitty` utilise `V8`, qui, dans webR, a besoin d'appels
 * synchrones, donc de SharedArrayBuffer, que le navigateur n'autorise que
 * sur une page "cross-origin isolated". GitHub Pages ne permet pas d'ajouter
 * les en-têtes nécessaires : ce service worker les ajoute à chaque réponse.
 * Il est enregistré par include/coi.html (rechargement unique de la page).
 */
const coep = new URL(self.location).searchParams.get("coep") || "require-corp";

self.addEventListener("install", () => self.skipWaiting());
self.addEventListener("activate", (event) => event.waitUntil(self.clients.claim()));

self.addEventListener("fetch", (event) => {
  let request = event.request;
  if (request.cache === "only-if-cached" && request.mode !== "same-origin") return;
  if (coep === "credentialless" && request.mode === "no-cors") {
    request = new Request(request, { credentials: "omit" });
  }
  event.respondWith(
    fetch(request).then((response) => {
      if (response.status === 0) return response; // réponse opaque : inchangée
      const headers = new Headers(response.headers);
      headers.set("Cross-Origin-Embedder-Policy", coep);
      headers.set("Cross-Origin-Opener-Policy", "same-origin");
      return new Response(response.body, {
        status: response.status,
        statusText: response.statusText,
        headers,
      });
    })
  );
});
