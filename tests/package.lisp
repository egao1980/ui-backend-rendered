(defpackage #:ui-backend-rendered/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:core #:ui-backend-rendered)
                    (#:ui #:stack-ui)
                    (#:headless #:stack-ui-headless)
                    (#:gallery #:stack-ui-gallery)
                    (#:canvas #:canvas-protocol)
                    (#:logic #:logic-protocol)
                    (#:threads #:concurrency-protocol)))
