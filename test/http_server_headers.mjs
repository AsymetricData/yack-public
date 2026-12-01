









import net from "node:net";

const port = Number(process.argv[2] ?? "18093");
const host = "127.0.0.1";
const TIMEOUT_MS = 20000;
const H = "Host: headers\r\n";

function fail(message) {
  console.error(`FAIL http_server headers: ${message}`);
  process.exit(1);
}

function check(condition, message) {
  if (!condition) fail(message);
}

function request(text) {
  return new Promise((resolve, reject) => {
    const chunks = [];
    let done = false;
    const socket = net.createConnection({ host, port });
    const timer = setTimeout(() => {
      if (done) return;
      done = true;
      socket.destroy();
      reject(new Error(`timeout after ${TIMEOUT_MS} ms`));
    }, TIMEOUT_MS);
    socket.on("connect", () => {
      socket.write(text);
      socket.end();
    });
    socket.on("data", (chunk) => chunks.push(chunk));
    socket.on("error", (error) => {
      if (done) return;
      done = true;
      clearTimeout(timer);
      if (chunks.length > 0) resolve({ raw: Buffer.concat(chunks), closed: false });
      else reject(error);
    });
    socket.on("close", () => {
      if (done) return;
      done = true;
      clearTimeout(timer);
      resolve({ raw: Buffer.concat(chunks), closed: true });
    });
  });
}

function parse(reply) {
  const text = reply.raw.toString("latin1");
  const end = text.indexOf("\r\n\r\n");
  check(end >= 0, "missing blank line in response");
  return {
    status: text.slice(0, text.indexOf("\r\n")),
    raw: reply.raw,
    head: text.slice(0, end + 4),
    lines: text.slice(0, end).split("\r\n").slice(1),
    body: reply.raw.subarray(end + 4),
    closed: reply.closed,
  };
}

function count(lines, prefix) {
  return lines.filter((line) => line.startsWith(prefix)).length;
}

const DATE = /^Date: [A-Z][a-z]{2}, \d{2} [A-Z][a-z]{2} \d{4} \d{2}:\d{2}:\d{2} GMT$/;

async function internal_error(path, label, forbidden) {
  const reply = parse(await request(`GET ${path} HTTP/1.1\r\n${H}Connection: close\r\n\r\n`));
  check(reply.status === "HTTP/1.1 500 Internal Server Error",
    `${label}: expected 500, got ${reply.status}`);
  check(reply.lines.length === 3,
    `${label}: expected only Date/Content-Length/Connection, got ${reply.lines.length} header lines`);
  check(count(reply.lines, "Date: ") === 1 && DATE.test(reply.lines[0]),
    `${label}: bad server Date`);
  check(count(reply.lines, "Content-Length: ") === 1 &&
        reply.lines.some((line) => line === "Content-Length: 0"),
    `${label}: expected a single Content-Length: 0`);
  check(count(reply.lines, "Connection: close") === 1,
    `${label}: expected a single Connection: close`);
  for (const needle of forbidden) {
    check(!reply.head.includes(needle), `${label}: leaked ${needle}`);
  }
  check(reply.body.length === 0, `${label}: body was not dropped`);
}

await internal_error("/inject-value", "CRLF in value",
  ["X-Injected", "X-Ok", "secret"]);
await internal_error("/inject-name-space", "space in name", ["X Bad", "secret"]);
await internal_error("/inject-name-colon", "colon in name", ["X:Bad", "secret"]);
await internal_error("/inject-name-newline", "LF in name", ["X\nEvil", "secret"]);
await internal_error("/inject-nul", "NUL in value", ["secret"]);

{
  const reply = parse(await request(`GET /envelope HTTP/1.1\r\n${H}Connection: close\r\n\r\n`));
  check(reply.status === "HTTP/1.1 200 OK", `envelope: bad status ${reply.status}`);
  check(reply.lines.length === 4, `envelope: ${reply.lines.length} header lines`);
  check(count(reply.lines, "Date: ") === 1 && DATE.test(reply.lines[0]),
    "envelope: expected exactly one server Date");
  check(count(reply.lines, "Content-Length: ") === 1 &&
        reply.lines.some((line) => line === "Content-Length: 3"),
    "envelope: expected exactly one Content-Length: 3");
  check(count(reply.lines, "Transfer-Encoding:") === 0,
    "envelope: dispatcher Transfer-Encoding was rendered");
  check(reply.lines.some((line) => line === "X-Keep: yes"),
    "envelope: unrelated dispatcher header was dropped");
  check(reply.body.toString("latin1") === "abc", "envelope: wrong body");
}

{



  const reply = parse(await request(`GET /close HTTP/1.1\r\n${H}\r\n`));
  check(reply.status === "HTTP/1.1 200 OK", `close: bad status ${reply.status}`);
  check(count(reply.lines, "Connection: ") === 1 &&
        reply.lines.some((line) => line === "Connection: close"),
    "close: expected a single Connection: close");
  check(reply.lines.some((line) => line === "X-Keep: yes"),
    "close: unrelated dispatcher header was dropped");
  check(reply.body.toString("latin1") === "bye", "close: wrong body");
  check(reply.closed === true, "close: server did not close the connection");
}

{
  const reply = parse(await request(`GET /not-modified HTTP/1.1\r\n${H}Connection: close\r\n\r\n`));
  check(reply.status === "HTTP/1.1 304 Not Modified", `304: bad status ${reply.status}`);
  check(count(reply.lines, "Content-Length:") === 0,
    "304: must not send Content-Length");
  check(reply.lines.some((line) => line === "X-Ignored: nope"),
    "304: unrelated dispatcher header was dropped");
  check(reply.body.length === 0, "304: body bytes were sent");
}

{
  const reply = parse(await request(`GET /many HTTP/1.1\r\n${H}Connection: close\r\n\r\n`));
  check(reply.status === "HTTP/1.1 200 OK", `many: bad status ${reply.status}`);
  check(reply.lines.length === 5003,
    `many: expected 5003 header lines, got ${reply.lines.length}`);
  check(DATE.test(reply.lines[0]), "many: missing server Date");
  for (let i = 0; i < 5000; i += 1) {
    const expected = `X-Order-${i}: v${i}`;
    check(reply.lines[i + 1] === expected,
      `many: header ${i} was ${JSON.stringify(reply.lines[i + 1])}, expected ${expected}`);
  }
  check(reply.lines[5001] === "Content-Length: 2", "many: wrong Content-Length");
  check(reply.lines[5002] === "Connection: close", "many: wrong Connection");
  check(reply.body.toString("latin1") === "ok", "many: wrong body");
  console.log(`ok http_server headers: 5000 headers, ${reply.raw.length} bytes`);
}

console.log("ok http_server headers: raw responses");
