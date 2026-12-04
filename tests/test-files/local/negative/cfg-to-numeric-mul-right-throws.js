/*---
desc: mul converts the right operand before rejecting a BigInt type mismatch
negative:
  phase: runtime
  type: RangeError
---*/

var right = Object();
function convert() {
    throw new RangeError("right conversion");
}
right[Symbol.toPrimitive] = convert;
BigInt("1") * right;
