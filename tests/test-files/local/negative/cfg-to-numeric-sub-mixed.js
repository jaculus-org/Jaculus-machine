/*---
desc: sub rejects mixed Number and BigInt operands
negative:
  phase: runtime
  type: TypeError
---*/

BigInt("1") - 2;
