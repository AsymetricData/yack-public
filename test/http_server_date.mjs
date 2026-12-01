







import net from "node:net";

const port = Number(process.argv[2] ?? "18670");
const host = "127.0.0.1";

function fail(message) {
  console.error(`FAIL http_server date: ${message}`);
  process.exit(1);
}

function request(text, timeoutMs = 8000) {
  return new Promise((resolve, reject) => {
    const chunks = [];
    let settled = false;
    const socket = net.createConnection({ host, port }, () => {
      socket.write(text);
      if (text.endsWith("\r\n\r\n")) socket.end();
    });
    const timer = setTimeout(() => {
      if (settled) return;
      settled = true;
      socket.destroy();
      resolve(Buffer.concat(chunks).toString("latin1"));
    }, timeoutMs);
    socket.on("data", (chunk) => chunks.push(chunk));
    socket.on("error", (error) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      if (chunks.length > 0) resolve(Buffer.concat(chunks).toString("latin1"));
      else reject(error);
    });
    socket.on("close", () => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      resolve(Buffer.concat(chunks).toString("latin1"));
    });
  });
}

function get(path) {
  return request(`GET ${path} HTTP/1.1\r\nHost: date\r\nConnection: close\r\n\r\n`);
}

function dateOf(raw) {
  const match = /^Date: (.*)\r$/m.exec(raw);
  if (!match) fail(`no Date header in response:\n${raw}`);
  return match[1];
}

function secondsOf(date) {
  const parsed = Date.parse(date);
  if (Number.isNaN(parsed)) fail(`unparsable Date: ${date}`);
  return Math.floor(parsed / 1000);
}

function nowSeconds() {
  return Math.floor(Date.now() / 1000);
}

function checkFresh(label, date, referenceDate) {
  const delta = Math.abs(nowSeconds() - secondsOf(date));
  if (delta > 1) {
    fail(`${label}: Date ${date} is ${delta}s from client clock ${new Date().toUTCString()}`);
  }
  if (referenceDate && date === referenceDate) {
    fail(`${label}: stale Date ${date} reused`);
  }
}


const first = await get("/");
const firstDate = dateOf(first);
checkFresh("date-fresh", firstDate);
console.log("ok date-fresh");


for (let round = 0; round < 3; round++) {
  const start = nowSeconds();
  const dates = [];
  for (let i = 0; i < 3; i++) dates.push(dateOf(await get("/")));
  if (nowSeconds() === start) {
    if (dates.some((date) => date !== dates[0])) {
      fail(`same-second dates differ: ${dates.join(" | ")}`);
    }
    console.log("ok date-cached");
    break;
  }
  if (round === 2) console.log("ok date-cached (skipped: all rounds crossed a second)");
}


await new Promise((resolve) => setTimeout(resolve, 1100));
const laterDate = dateOf(await get("/"));
if (laterDate === firstDate) fail(`Date did not change after one second: ${laterDate}`);
checkFresh("date-refreshed", laterDate);
const againDate = dateOf(await get("/"));
if (nowSeconds() !== secondsOf(laterDate) && againDate === laterDate) {
  fail("Date did not refresh after the second changed again");
}
console.log("ok date-refreshed");
console.log("ok date-cached-again");




await new Promise((resolve) => setTimeout(resolve, 2500));
const bad = dateOf(await request("BAD\r\n\r\n"));
checkFresh("error-400", bad, firstDate);
console.log("ok date-error-400-fresh");




const timeout = dateOf(
  await request("GET / HTTP/1.1\r\nHost: date\r\n", 10000),
);
checkFresh("error-408", timeout, firstDate);
console.log("ok date-error-408-fresh");

console.log("ok http_server date cache");
