/*---
desc: mul rejects mixed Number and BigInt operands
negative:
  phase: runtime
  type: TypeError
---*/

2 * BigInt("1");
