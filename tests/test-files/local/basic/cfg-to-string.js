/*---
desc: Addition converts primitive values to strings explicitly
---*/

if ("" + true !== "true") throw new Error("true");
if ("" + false !== "false") throw new Error("false");
if (undefined + "" !== "undefined") throw new Error("undefined");
var nil = Object.getPrototypeOf(Object.prototype);
if (nil + "" !== "null") throw new Error("null");
if ("" + 42 !== "42") throw new Error("integer");
if ("" + Number("-0") !== "0") throw new Error("negative-zero");
if ("" + NaN !== "NaN") throw new Error("nan");
if ("" + Infinity !== "Infinity") throw new Error("infinity");
if ("" + -Infinity !== "-Infinity") throw new Error("negative-infinity");
if ("" + Number("1e21") !== "1e+21") throw new Error("exponent");
if ("" + (1 / 3) !== "0.3333333333333333") throw new Error("fraction");
if (BigInt("-100000000000000000000") + "" !== "-100000000000000000000") throw new Error("bigint");
if ("already" + " string" !== "already string") throw new Error("strings");
$DONE();
