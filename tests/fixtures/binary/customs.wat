;; Custom sections at each anchor the model gives, before and after present
;; and absent sections, and with no placement (after the last section).
(module
  (@custom "first" (before type) "1")
  (@custom "after-type" (after type) "2")
  (@custom "before-func" (before func) "")
  (@custom "after-global" (after global) "absent global section")
  (@custom "after-code" (after code) "\00\ff")
  (@custom "after-data" (after data) "end")
  (@custom "trailing" "no placement")
  (type (func))
  (func (type 0))
  (memory 1)
  (data (i32.const 0) "d"))
