/*---
desc: Addition rejects Number mixed with BigInt
negative:
  phase: runtime
  type: TypeError
---*/

1 + BigInt("1");
