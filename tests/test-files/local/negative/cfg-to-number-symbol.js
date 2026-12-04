/*---
desc: ToNumber rejects Symbol primitives
negative:
  phase: runtime
  type: TypeError
---*/

+Symbol("value");
