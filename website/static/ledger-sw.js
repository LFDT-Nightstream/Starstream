// Serves the in-browser ledger of each open ledger terminal page at
// `/ledger-node/<id>/`, where `<id>` is the client id of that page, which it
// asks for with a `client-id` message, forwarding each request to that page.

const LEDGER_PATH = "/ledger-node/";
const PAGE_CHECK_INTERVAL = 1000;
const ACK_TIMEOUT = 10_000;

self.addEventListener("install", () => self.skipWaiting());

self.addEventListener("activate", (event) => {
  event.waitUntil(self.clients.claim());
});

self.addEventListener("message", (event) => {
  if (event.data?.type === "client-id") {
    event.ports[0]?.postMessage(event.source.id);
  }
});

self.addEventListener("fetch", (event) => {
  const url = new URL(event.request.url);
  if (
    url.origin === self.location.origin &&
    url.pathname.startsWith(LEDGER_PATH)
  ) {
    event.respondWith(forward(event.request));
  }
});

async function forward(request) {
  const [, id] =
    new URL(request.url).pathname.match(
      new RegExp(`^${LEDGER_PATH}([^/]+)/`),
    ) ?? [];
  const page = id && (await self.clients.get(id));
  if (!page) {
    return new Response("no open ledger terminal page serves this ledger", {
      status: 503,
    });
  }
  const headers = [];
  request.headers.forEach((value, name) => headers.push([name, value]));
  const body =
    request.method === "GET" || request.method === "HEAD"
      ? undefined
      : await request.arrayBuffer();
  const { port1, port2 } = new MessageChannel();
  return new Promise((resolve) => {
    let acked = false;
    const done = (response) => {
      clearInterval(timer);
      clearTimeout(deadline);
      resolve(response);
    };
    const deadline = setTimeout(() => {
      if (!acked) {
        done(
          new Response("the ledger terminal page did not answer", {
            status: 503,
          }),
        );
      }
    }, ACK_TIMEOUT);
    const timer = setInterval(async () => {
      if (!(await self.clients.get(page.id))) {
        done(
          new Response("the ledger terminal page was closed", { status: 503 }),
        );
      }
    }, PAGE_CHECK_INTERVAL);
    port1.onmessage = ({ data }) => {
      if (data.ack) {
        acked = true;
        return;
      }
      done(
        new Response(data.body.byteLength > 0 ? data.body : null, {
          status: data.status,
          headers: data.headers,
        }),
      );
    };
    page.postMessage(
      {
        type: "ledger-request",
        request: { method: request.method, url: request.url, headers, body },
      },
      [port2],
    );
  });
}
