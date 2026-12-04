/*---
desc: A noncallable toPrimitive method throws a TypeError
negative:
  phase: runtime
  type: TypeError
---*/

var input = Object();
input[Symbol.toPrimitive] = 0;
input + 1;
