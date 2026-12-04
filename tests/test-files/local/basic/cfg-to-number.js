/*---
desc: ToNumber converts primitives and objects using the number hint
---*/

if (+true !== 1) throw new Error("true");
if (+false !== 0) throw new Error("false");
var nil = Object.getPrototypeOf(Object.prototype);
if (+nil !== 0) throw new Error("null");
if (!Number.isNaN(+undefined)) throw new Error("undefined");
if (+" \t\n" !== 0) throw new Error("whitespace");
if (+" 12.5 " !== 25 / 2) throw new Error("decimal");
if (+"0x10" !== 16) throw new Error("hexadecimal");
if (+"0b11" !== 3) throw new Error("binary");
if (+"0o10" !== 8) throw new Error("octal");
if (+"Infinity" !== Infinity) throw new Error("infinity");
if (1 / +"-0" !== -Infinity) throw new Error("negative-zero");
if (!Number.isNaN(+"12x")) throw new Error("invalid-number");
if (!Number.isNaN(+"1_000")) throw new Error("numeric-separator");
if (!Number.isNaN(+"1n")) throw new Error("bigint-suffix");

var object = Object();
function convert(hint) {
    if (hint !== "number") throw new Error("number-hint");
    return "7";
}
object[Symbol.toPrimitive] = convert;
if (+object !== 7) throw new Error("exotic-conversion");
object[Symbol.toPrimitive] = undefined;
function first() {
    return Object();
}
function second() {
    return "8";
}
object.valueOf = first;
object.toString = second;
if (+object !== 8) throw new Error("ordinary-conversion");
if (+new Date(5) !== 5) throw new Error("date-number-hint");
$DONE();
