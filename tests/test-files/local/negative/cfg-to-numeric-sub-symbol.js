/*---
desc: sub rejects a Symbol before converting the right operand
negative:
  phase: runtime
  type: TypeError
---*/

var right = Object();
function convert() {
    throw new RangeError("right conversion");
}
right.valueOf = convert;
Symbol("left") - right;
