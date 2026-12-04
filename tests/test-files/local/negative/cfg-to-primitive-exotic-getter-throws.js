/*---
desc: Exceptions from the toPrimitive getter propagate without fallback
negative:
  phase: runtime
  type: RangeError
---*/

var input = Object();
var descriptor = Object();
function getExotic() {
    throw new RangeError("exotic getter");
}
function fallback() {
    throw new ReferenceError("must not fall back");
}
descriptor["get"] = getExotic;
Object.defineProperty(input, Symbol.toPrimitive, descriptor);
input.valueOf = fallback;
input + 1;
