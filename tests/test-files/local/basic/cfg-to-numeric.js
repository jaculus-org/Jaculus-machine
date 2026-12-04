/*---
desc: Subtraction and multiplication convert operands to Number or BigInt
---*/

if ("12.5" - true !== 23 / 2) throw new Error("sub-conversion");
if ("6" * "7" !== 42) throw new Error("mul-conversion");
var nil = Object.getPrototypeOf(Object.prototype);
if (nil - false !== 0) throw new Error("null-and-false");
if (!Number.isNaN(undefined * 2)) throw new Error("undefined");
if (1 / ("0" * -1) !== -Infinity) throw new Error("converted-negative-zero");
if (1 / ("-0" - 0) !== -Infinity) throw new Error("sub-negative-zero");
if ("2147483648" - 1 !== 2147483647) throw new Error("sub-overflow");
if ("2147483647" * 2 !== Number("4294967294")) throw new Error("mul-overflow");
if ("0.5" * 2 !== 1) throw new Error("float-int");
if (2 * "0.5" !== 1) throw new Error("int-float");

var left = Object();
var right = Object();
var order = "";
function leftConversion(hint) {
    if (hint !== "number") throw new Error("left-hint");
    order = order + "l";
    return "9";
}
function rightConversion(hint) {
    if (hint !== "number") throw new Error("right-hint");
    order = order + "r";
    return 3;
}
left[Symbol.toPrimitive] = leftConversion;
right[Symbol.toPrimitive] = rightConversion;
if (left - right !== 6) throw new Error("object-subtraction");
if (order !== "lr") throw new Error("sub-conversion-order");
order = "";
if (left * right !== 27) throw new Error("object-multiplication");
if (order !== "lr") throw new Error("mul-conversion-order");

var big = BigInt("100000000000000000000");
if (big - BigInt("1") !== BigInt("99999999999999999999")) throw new Error("bigint-subtraction");
if (big * BigInt("3") !== BigInt("300000000000000000000")) throw new Error("bigint-multiplication");
function bigConversion(hint) {
    if (hint !== "number") throw new Error("bigint-hint");
    return big;
}
left[Symbol.toPrimitive] = bigConversion;
if (left - BigInt("1") !== BigInt("99999999999999999999")) throw new Error("bigint-object-subtraction");
if (BigInt("3") * left !== BigInt("300000000000000000000")) throw new Error("bigint-object-multiplication");
$DONE();
