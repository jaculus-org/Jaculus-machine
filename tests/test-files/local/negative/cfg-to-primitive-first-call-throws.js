/*---
desc: A valueOf exception prevents calling the second ordinary conversion method
negative:
  phase: runtime
  type: ReferenceError
---*/

var input = Object();
function first() {
    throw new ReferenceError("valueOf");
}
function second() {
    throw new RangeError("must not call toString");
}
input.valueOf = first;
input.toString = second;
input + 1;
