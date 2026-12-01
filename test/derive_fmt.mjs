

import { spawnSync } from "node:child_process";

const binary = process.argv[2];
if (!binary) {
  console.error("usage: node derive_fmt.mjs <extension-binary>");
  process.exit(2);
}

const shape = {
  kind: "datatype",
  name: "shape",
  params: [],
  constructors: [
    { name: "Circle", arg: "int" },
    { name: "Rect", arg: "int * int" },
    { name: "Empty", arg: null },
  ],
};
const user = {
  kind: "record",
  name: "user",
  params: [],
  fields: [
    { name: "id", type: "int" },
    { name: "name", type: "string" },
    { name: "admin", type: "bool" },
  ],
};
const point = {
  kind: "record",
  name: "point",
  params: [],
  fields: [
    { name: "x", type: "int64" },
    { name: "y", type: "float" },
  ],
};

function request(decl, payload) {
  return {
    version: 1,
    kind: "decl",
    name: "deriving",
    payload,
    file: "derive_fmt.yack",
    dir: ".",
    line: 1,
    column: 1,
    decl,
    imports: ["yack/json", "yack/string"],
  };
}

let output = "";
for (const item of [
  request(shape, "eq, show"),
  request(user, "eq, show, json"),
  request(point, "eq, show"),
]) {
  const child = spawnSync(binary, [], {
    input: JSON.stringify(item),
    encoding: "utf8",
  });
  if (child.status !== 0) {
    console.error(child.stderr);
    process.exit(1);
  }
  const answer = JSON.parse(child.stdout);
  if (!answer.ok) {
    console.error(answer.error ?? "no source in response");
    process.exit(1);
  }
  output += (output === "" ? "" : "\n") + answer.ok;
}
process.stdout.write(output);
