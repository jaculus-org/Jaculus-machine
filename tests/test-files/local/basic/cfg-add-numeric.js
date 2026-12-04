/*---
desc: Addition converts non-string primitives to numeric values and preserves string precedence
---*/

if (true + true !== 2) throw new Error("booleans");
var nil = Object.getPrototypeOf(Object.prototype);
if (nil + true !== 1) throw new Error("null");
if (!Number.isNaN(undefined + 1)) throw new Error("undefined");
if (true + 2147483647 !== Number("2147483648")) throw new Error("integer-overflow");
if (true + Number("0.5") !== 3 / 2) throw new Error("int-float");
if (Number("0.5") + true !== 3 / 2) throw new Error("float-int");
if (true + "1" !== "true1") throw new Error("string-precedence");

var big = BigInt("100000000000000000000");
if (big + BigInt("1") !== BigInt("100000000000000000001")) throw new Error("bigint-addition");
if (big + "1" !== "1000000000000000000001") throw new Error("bigint-string");
if ("1" + big !== "1100000000000000000000") throw new Error("string-bigint");

var object = Object();
function convert(hint) {
    if (hint !== "default") throw new Error("addition-hint");
    return big;
}
object[Symbol.toPrimitive] = convert;
if (object + BigInt("1") !== BigInt("100000000000000000001")) throw new Error("object-bigint");
if (object + "!" !== "100000000000000000000!") throw new Error("object-string");

function numberConversion(hint) {
    if (hint !== "default") throw new Error("number-object-hint");
    return true;
}
object[Symbol.toPrimitive] = numberConversion;
if (object + true !== 2) throw new Error("object-numeric-conversion");
$DONE();
