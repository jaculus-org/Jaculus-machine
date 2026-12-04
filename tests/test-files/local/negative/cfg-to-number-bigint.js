/*---
desc: ToNumber rejects BigInt even when returned by object conversion
negative:
  phase: runtime
  type: TypeError
---*/

var object = Object();
function convert() {
    return BigInt("1");
}
object[Symbol.toPrimitive] = convert;
+object;
