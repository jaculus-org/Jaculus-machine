/*---
desc: mul aborts before converting the right operand when the left conversion throws
negative:
  phase: runtime
  type: ReferenceError
---*/

var left = Object();
var right = Object();
function first() {
    throw new ReferenceError("left conversion");
}
function second() {
    throw new RangeError("right conversion");
}
left.valueOf = first;
right.valueOf = second;
left * right;
