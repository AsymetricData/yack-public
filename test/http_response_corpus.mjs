











import net from "node:net";

const port = Number(process.argv[2] ?? "18640");
const group = process.argv[3] ?? "app";
const host = "127.0.0.1";
const TIMEOUT_MS = 15000;

const H = "Host: corpus\r\n";

const cases = {
  app: [
    ["get-keepalive-then-close",
      `GET / HTTP/1.1\r\n${H}\r\n` +
      `GET / HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["head", `HEAD / HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["head-big", `HEAD /big HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["post-sum-keepalive",
      `POST /sum HTTP/1.1\r\n${H}Content-Length: 17\r\n\r\n{"items":[1,2,3]}` +
      `POST /sum HTTP/1.1\r\n${H}Content-Length: 17\r\nConnection: close\r\n\r\n{"items":[4,5,6]}`],
    ["post-echo", `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nConnection: close\r\n\r\nhello`],
    ["post-echo-chunked",
      `POST /echo HTTP/1.1\r\n${H}Transfer-Encoding: chunked\r\nConnection: close\r\n\r\n` +
      `5\r\nhello\r\n0\r\n\r\n`],
    ["post-echo-expect",
      `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nExpect: 100-continue\r\nConnection: close\r\n\r\nhello`],
    ["http10-close", `GET / HTTP/1.0\r\n\r\n`],
    ["http10-keepalive",
      `GET / HTTP/1.0\r\nConnection: keep-alive\r\n\r\n` +
      `GET / HTTP/1.0\r\nConnection: close\r\n\r\n`],
    ["pipelined-three",
      `GET / HTTP/1.1\r\n${H}\r\n` +
      `GET /nocontent HTTP/1.1\r\n${H}\r\n` +
      `GET /nope HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["get-origin", `GET /origin HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["get-nocontent", `GET /nocontent HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["get-big", `GET /big HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["unknown-route", `GET /nope HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["method-not-allowed", `PUT / HTTP/1.1\r\n${H}Content-Length: 0\r\nConnection: close\r\n\r\n`],
    ["absolute-form", `GET http://example.com/origin HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["options-star", `OPTIONS * HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["bad-version", `GET / HTTP/2.0\r\n${H}Connection: close\r\n\r\n`],
    ["malformed-request-line", `GET /\r\n\r\n`],
    ["duplicate-cl-equal",
      `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello`],
    ["duplicate-cl-conflict",
      `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nContent-Length: 6\r\nConnection: close\r\n\r\nhello`],
    ["cl-plus-te",
      `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\nhello`],
    ["headers-too-large",
      `GET / HTTP/1.1\r\n${H}X-Pad: ${"a".repeat(20000)}\r\nConnection: close\r\n\r\n`],
    ["body-too-large",
      `POST /echo HTTP/1.1\r\n${H}Content-Length: 20000\r\nConnection: close\r\n\r\n`],
  ],
  "app-small-response": [
    ["get-big-oversize", `GET /big HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
  ],
  json: [
    ["post-sum", `POST /sum HTTP/1.1\r\n${H}Content-Length: 17\r\nConnection: close\r\n\r\n{"items":[1,2,3]}`],
    ["post-sum-query", `POST /sum?x=1&y=2 HTTP/1.1\r\n${H}Content-Length: 17\r\nConnection: close\r\n\r\n{"items":[1,2,3]}`],
    ["post-sum-keepalive",
      `POST /sum HTTP/1.1\r\n${H}Content-Length: 17\r\n\r\n{"items":[1,2,3]}` +
      `POST /sum HTTP/1.1\r\n${H}Content-Length: 13\r\nConnection: close\r\n\r\n{"items":[7]}`],
    ["post-sum-chunked",
      `POST /sum HTTP/1.1\r\n${H}Transfer-Encoding: chunked\r\nConnection: close\r\n\r\n` +
      `11\r\n{"items":[1,2,3]}\r\n0\r\n\r\n`],
    ["post-sum-bad-json", `POST /sum HTTP/1.1\r\n${H}Content-Length: 3\r\nConnection: close\r\n\r\nxxx`],
    ["get-sum-method", `GET /sum HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["unknown-route", `GET /nope HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["http10-keepalive",
      `POST /sum HTTP/1.0\r\nContent-Length: 17\r\nConnection: keep-alive\r\n\r\n{"items":[1,2,3]}` +
      `POST /sum HTTP/1.0\r\nContent-Length: 13\r\nConnection: close\r\n\r\n{"items":[9]}`],
  ],
  ranges: [
    ["root", `GET / HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["param", `GET /hello/alice HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["param-extra-segment", `GET /hello/alice/extra HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["param-empty-segment", `GET /hello//alice HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["param-leading-slashes", `GET //hello///alice HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["param-missing", `GET /hello/ HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["wildcard", `GET /files/a/b/c.txt HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["wildcard-empty-segments", `GET /files//x//y HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["wildcard-empty", `GET /files/ HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["literal", `GET /a/b/c HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["literal-empty-segments", `GET /a//b//c HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["literal-too-long", `GET /a/b/c/d HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["literal-too-short", `GET /a/b HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["post-echo", `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nConnection: close\r\n\r\nhello`],
  ],
  webapp: [
    ["home", `GET / HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["router-param", `GET /hello/alice HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["router-param-missing", `GET /hello/ HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["query-string", `GET /hello/bob?x=1 HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["mount", `GET /api/ping HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["cookie-none", `GET /theme HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["cookie-value", `GET /theme HTTP/1.1\r\n${H}Cookie: theme=dark; other=1\r\nConnection: close\r\n\r\n`],
    ["set-cookie", `GET /set-theme HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["session-missing", `GET /me HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["session-unknown", `GET /me HTTP/1.1\r\n${H}Cookie: yack_sid=unknown-id\r\nConnection: close\r\n\r\n`],
    ["post-echo", `POST /echo HTTP/1.1\r\n${H}Content-Length: 5\r\nConnection: close\r\n\r\nhello`],
    ["unknown-route", `GET /nope HTTP/1.1\r\n${H}Connection: close\r\n\r\n`],
    ["method-not-allowed", `DELETE /echo HTTP/1.1\r\n${H}Content-Length: 0\r\nConnection: close\r\n\r\n`],
  ],
};

const selected = cases[group];
if (!selected) {
  console.error(`unknown corpus group: ${group}`);
  process.exit(2);
}

function mask(buffer) {
  return buffer
    .toString("latin1")
    .replace(/^Date: .*\r$/gm, "Date: <masked>")
    .replace(/\nDate: .*\r$/gm, "\nDate: <masked>");
}

function runCase(text) {
  return new Promise((resolve, reject) => {
    const chunks = [];
    let settled = false;
    const socket = net.createConnection({ host, port }, () => {
      socket.write(text);
      socket.end();
    });
    const timer = setTimeout(() => {
      if (settled) return;
      settled = true;
      socket.destroy();
      reject(new Error(`timeout after ${TIMEOUT_MS} ms, got ${Buffer.concat(chunks).length} bytes`));
    }, TIMEOUT_MS);
    socket.on("data", (chunk) => chunks.push(chunk));
    socket.on("error", (error) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);


      if (chunks.length > 0) resolve(Buffer.concat(chunks));
      else reject(error);
    });
    socket.on("close", () => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      resolve(Buffer.concat(chunks));
    });
  });
}

let output = "";
for (const [name, text] of selected) {
  const raw = await runCase(text);
  output += `\n### ${group}/${name}\n`;
  output += mask(raw);
  if (!output.endsWith("\n")) output += "\n";
}
process.stdout.write(output);
