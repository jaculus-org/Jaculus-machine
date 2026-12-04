/*---
desc: Ordinary conversion tries valueOf then toString once and rejects object results
negative:
  phase: runtime
  type: TypeError
---*/

var input = Object();
var stage = 0;
function first() {
    if (stage !== 0) throw new RangeError("valueOf order");
    stage = 1;
    return Object();
}
function second() {
    if (stage !== 1) throw new RangeError("toString order");
    stage = 2;
    return Object();
}
input.valueOf = first;
input.toString = second;
input + 1;
