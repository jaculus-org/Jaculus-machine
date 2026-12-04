/*---
desc: Ordinary primitive conversion handles absent methods and reads fallback methods lazily
---*/

var object = Object();
var key = Symbol.toPrimitive;
function numberValue() {
    return 7;
}
object.valueOf = numberValue;
object[key] = Object.getPrototypeOf(Object.prototype);
if (object + 0 !== 7) throw new Error("null-exotic-method");
object[key] = undefined;
if (object + 0 !== 7) throw new Error("undefined-exotic-method");

function stringValue() {
    return "ok";
}
object.valueOf = 0;
object.toString = stringValue;
if (1 + object !== "1ok") throw new Error("skip-noncallable-valueOf");

function objectValue() {
    return Object();
}
object.valueOf = objectValue;
if (object + 1 !== "ok1") throw new Error("skip-object-result");

var order = "";
function secondMethod() {
    order = order + "call second";
    return "ok";
}
function secondGetter() {
    order = order + "get second,";
    return secondMethod;
}
var secondDescriptor = Object();
secondDescriptor["get"] = secondGetter;
secondDescriptor.configurable = true;
function firstMethod() {
    order = order + "call first,";
    Object.defineProperty(object, "toString", secondDescriptor);
    return Object();
}
function firstGetter() {
    order = order + "get first,";
    return firstMethod;
}
var firstDescriptor = Object();
firstDescriptor["get"] = firstGetter;
Object.defineProperty(object, "valueOf", firstDescriptor);
if (object + 1 !== "ok1") throw new Error("lazy-fallback-result");
if (order !== "get first,call first,get second,call second") throw new Error("lazy-fallback-order");

var plain = Object();
if ("" + plain !== "[object Object]") throw new Error("ordinary-method-receiver");
var date = new Date(0);
if (date + "" !== date.toString()) throw new Error("date-default-hint-and-receiver");
$DONE();
