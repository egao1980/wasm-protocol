(defpackage #:wasm-protocol/conformance
  (:use #:cl #:wasm-protocol)
  (:export
   ;; runner
   #:run-wast #:run-wast-files
   #:wast-report #:wast-report-name #:wast-report-kinds #:wast-report-passed
   #:wast-report-total #:wast-report-failures #:wast-report-summary
   #:wast-failure #:wast-failure-line #:wast-failure-kind #:wast-failure-reason
   ;; spectest and the frozen spec suite
   #:make-spectest #:spec-fixture-directory #:spec-fixture-files #:wast-report-skipped #:spec-superseded-commands))

(in-package #:wasm-protocol/conformance)
