/*---
desc: String concatenation preserves UTF-16 code units and embedded nulls
---*/

var nul = String.fromCharCode(0);
var joined = "a" + nul + "b";
if (joined.length !== 3) throw new Error("null-length");
if (joined.charCodeAt(1) !== 0) throw new Error("embedded-null");
if (joined.charCodeAt(2) !== 98) throw new Error("after-null");

var high = String.fromCharCode(55357);
var low = String.fromCharCode(56832);
joined = high + low;
if (joined.length !== 2) throw new Error("surrogate-pair-length");
if (joined.charCodeAt(0) !== 55357) throw new Error("high-surrogate");
if (joined.charCodeAt(1) !== 56832) throw new Error("low-surrogate");
if (joined + "!" !== String.fromCodePoint(128512) + "!") throw new Error("non-bmp-string");
joined = high + "x" + low;
if (joined.length !== 3) throw new Error("lone-surrogate-length");
if (joined.charCodeAt(0) !== 55357) throw new Error("lone-high-surrogate");
if (joined.charCodeAt(2) !== 56832) throw new Error("lone-low-surrogate");
joined = String.fromCharCode(233) + String.fromCharCode(8364);
if (joined.charCodeAt(0) !== 233) throw new Error("latin1");
if (joined.charCodeAt(1) !== 8364) throw new Error("wide-character");
if ("" + joined !== joined) throw new Error("empty-left");
if (joined + "" !== joined) throw new Error("empty-right");
$DONE();
