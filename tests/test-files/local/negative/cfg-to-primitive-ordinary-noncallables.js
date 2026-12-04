/*---
desc: Ordinary conversion throws when neither fallback method is callable
negative:
  phase: runtime
  type: TypeError
---*/

var input = Object();
input.valueOf = 0;
input.toString = false;
input + 1;
