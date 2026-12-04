/*---
desc: Addition rejects BigInt mixed with a converted Boolean
negative:
  phase: runtime
  type: TypeError
---*/

BigInt("1") + true;
