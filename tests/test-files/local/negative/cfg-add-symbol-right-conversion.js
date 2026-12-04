/*---
desc: Addition converts the right object before rejecting a left Symbol
negative:
  phase: runtime
  type: RangeError
---*/

var right = Object();
function convert() {
    throw new RangeError("right conversion");
}
right[Symbol.toPrimitive] = convert;
Symbol("left") + right;
