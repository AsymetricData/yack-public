import assert from 'node:assert/strict';
import { normalize } from './llvm_normalize.mjs';

let failures = 0;
function check(name, fn) {
  try {
    fn();
    console.log(`ok   ${name}`);
  } catch (err) {
    failures++;
    console.log(`FAIL ${name}\n${err.message}`);
  }
}

check('fresh names with different numbers are equal', () => {
  const a = `define i64 @f(i64 %x) {
entry:
  %t1 = add i64 %x, 1
  ret i64 %t1
}`;
  const b = a.replace(/%t1/g, '%t42');
  assert.equal(normalize(a), normalize(b));
  assert.equal(normalize(a), `define i64 @f(i64 %v0) {
v1:
  %v2 = add i64 %v0, 1
  ret i64 %v2
}`);
});

check('labels if.then4 and %if.then4 are renamed consistently', () => {
  const src = `define void @g(i1 %c) {
entry:
  br i1 %c, label %if.then4, label %if.end
if.then4:
  br label %if.end
if.end:
  %r = phi i64 [ 1, %entry ], [ 2, %if.then4 ]
  ret void
}`;
  assert.equal(normalize(src), `define void @g(i1 %v0) {
v1:
  br i1 %v0, label %v2, label %v3
v2:
  br label %v3
v3:
  %v4 = phi i64 [ 1, %v1 ], [ 2, %v2 ]
  ret void
}`);
});

check('type names are untouched', () => {
  const src = `%yack_data_node = type { i32, i1, { ptr, i32 } }
define ptr @h(ptr %p) {
entry:
  %n = getelementptr %yack_data_node, ptr %p, i32 0
  ret ptr %n
}`;
  assert.equal(normalize(src), `%yack_data_node = type { i32, i1, { ptr, i32 } }
define ptr @h(ptr %v0) {
v1:
  %v2 = getelementptr %yack_data_node, ptr %v0, i32 0
  ret ptr %v2
}`);
});

check('two functions have independent counters', () => {
  const src = `define i64 @a(i64 %x) {
  %y = add i64 %x, 1
  ret i64 %y
}
define i64 @b(i64 %p) {
  %q = add i64 %p, 2
  ret i64 %q
}`;
  assert.equal(normalize(src), `define i64 @a(i64 %v0) {
  %v1 = add i64 %v0, 1
  ret i64 %v1
}
define i64 @b(i64 %v0) {
  %v1 = add i64 %v0, 2
  ret i64 %v1
}`);
});

check('globals and text outside functions are untouched', () => {
  const src = `@.fmt = private unnamed_addr constant [4 x i8] c"%d\\0A\\00"
declare i32 @printf(ptr, ...)
define i32 @m() {
entry:
  ret i32 0
}`;
  const out = normalize(src);
  assert.ok(out.startsWith(`@.fmt = private unnamed_addr constant [4 x i8] c"%d\\0A\\00"\ndeclare i32 @printf(ptr, ...)\n`));
  assert.ok(out.includes('@printf') && out.includes('@m()'));
});

check('consistent rename of a local is invisible', () => {
  const a = `define i64 @f(i64 %x) {
entry:
  %n = add i64 %x, 1
  ret i64 %n
}`;
  const b = a.replace(/%x\b/g, '%xx');
  assert.equal(normalize(a), normalize(b));
});

check('reordering of instructions is visible', () => {
  const a = `define i64 @f(i64 %x) {
entry:
  %a = add i64 %x, 1
  %b = mul i64 %x, 3
  ret i64 %b
}`;
  const b = `define i64 @f(i64 %x) {
entry:
  %b = mul i64 %x, 3
  %a = add i64 %x, 1
  ret i64 %b
}`;
  assert.notEqual(normalize(a), normalize(b));
});

if (failures > 0) {
  console.log(`${failures} test(s) failed`);
  process.exit(1);
}
console.log('all llvm_normalize tests passed');
