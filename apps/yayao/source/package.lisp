;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :common-lisp-user)

(gwl:define-package :yayao
    (:documentation #.(glisp:system-description :yayao))
  (:export #:*markdown-extensions*
           #:*doc-package-specs*
           #:*default-doc-packages*
           #:register-doc-package
           #:parse-docstring
           #:audit-docstrings
           #:describe-symbol
           #:describe-symbol-markdown
           #:list-symbols
           #:search-docs
           #:docs-plist-string
           #:definition-source
           #:definition-source-string
           #:render-markdown
           #:install-standard-documentation
           #:ensure-sample-class
           #:sample-svg
           #:render-sample-svgs
           #:sample-class
           #:symbol-detail-html
           #:render-static-site
           #:export-lisply-corpus
           #:markdown->texinfo
           #:install-declt-markdown-hook
           #:generate-reference-manual))
