/*---
desc: String addition rejects a Symbol on the left
negative:
  phase: runtime
  type: TypeError
---*/

Symbol("left") + "text";
