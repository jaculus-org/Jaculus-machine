/*---
desc: A left toPrimitive exception prevents conversion of the right operand
negative:
  phase: runtime
  type: ReferenceError
---*/

var left = Object();
var right = Object();
function leftConversion(hint) {
    if (hint !== "default") throw new RangeError("wrong hint");
    throw new ReferenceError("left conversion");
}
function rightConversion() {
    throw new RangeError("must not convert right operand");
}
left[Symbol.toPrimitive] = leftConversion;
right[Symbol.toPrimitive] = rightConversion;
left + right;
