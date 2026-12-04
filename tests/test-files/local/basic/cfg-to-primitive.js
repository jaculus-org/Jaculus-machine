/*---
desc: Addition converts objects in order and passes the default hint
---*/

var order = "";
var left = Object();
var right = Object();

function leftValue() {
    order = order + "l";
    return 6;
}
function rightValue() {
    order = order + "r";
    return 7;
}
left.valueOf = leftValue;
right.valueOf = rightValue;
if (left + right !== 13) throw new Error("ordinary-conversion");
if (order !== "lr") throw new Error("conversion-order");

var key = Symbol.toPrimitive;
function exotic(hint) {
    if (hint !== "default") throw new Error("addition-hint");
    order = order + "e";
    return "x";
}
left[key] = exotic;
order = "";
var result = left + right;
if (result !== "x7") throw new Error("exotic-conversion");
if (order !== "er") throw new Error("exotic-conversion-order");
$DONE();
