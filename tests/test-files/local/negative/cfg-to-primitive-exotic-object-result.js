/*---
desc: An object returned by toPrimitive is rejected without ordinary fallback
negative:
  phase: runtime
  type: TypeError
---*/

var input = Object();
function exotic() {
    return Object();
}
function ordinary() {
    throw new RangeError("must not fall back");
}
input[Symbol.toPrimitive] = exotic;
input.valueOf = ordinary;
input + 1;
