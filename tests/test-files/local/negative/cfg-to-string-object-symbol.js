/*---
desc: String addition rejects a Symbol returned by right object conversion
negative:
  phase: runtime
  type: TypeError
---*/

var object = Object();
function convert(hint) {
    if (hint !== "default") throw new RangeError("addition hint");
    return Symbol("right");
}
object[Symbol.toPrimitive] = convert;
"text" + object;
