;; Text forms the model does not keep, so the reference encoder's choice is
;; not ours: an empty else arm (the reference writes 0x05), element items
;; written as expressions that are all ref.func (the reference keeps the
;; expression form), explicit (table 0) and (memory 0) (the reference uses
;; the explicit-index flags). Compared as models only.
(module
  (table 1 funcref)
  (memory 1)
  (func $f
    (if (i32.const 0) (then nop) (else)))
  (elem (i32.const 0) funcref (ref.func $f))
  (elem (table 0) (i32.const 0) func $f)
  (elem declare funcref (ref.func $f))
  (data (memory 0) (i32.const 0) "x"))
