/*---
desc: The second ordinary method is fetched after the first returns an object
negative:
  phase: runtime
  type: RangeError
---*/

var input = Object();
var descriptor = Object();
var stage = 0;
function first() {
    if (stage !== 0) throw new ReferenceError("valueOf order");
    stage = 1;
    return Object();
}
function getSecond() {
    if (stage !== 1) throw new ReferenceError("toString fetched too early");
    throw new RangeError("second getter");
}
input.valueOf = first;
descriptor["get"] = getSecond;
Object.defineProperty(input, "toString", descriptor);
input + 1;
