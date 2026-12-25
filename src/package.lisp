(defpackage #:encoding-protocol
  (:use #:cl)
  (:nicknames #:stack-encoding)
  (:export #:encoding-error
           #:encoding-encode-error
           #:encoding-decode-error
           #:encoding-unknown-encoding
           #:encoding-transcode-error
           #:encoding-error-message
           #:encoding-unknown-encoding-encoding
           #:encoding-transcode-error-encoding
           #:encoding-decode-error-character

           #:encoding-backend
           #:encoding-backend-encoding
           #:encoding-backend-pad
           #:encoding-backend-strict
           #:*encoding-backend*
           #:*encoding*
           #:make-encoding-backend
           #:use-encoding-backend
           #:normalize-encoding

           #:encode
           #:decode
           #:encode-to-octets
           #:decode-octets
           #:encode-base16
           #:decode-base16
           #:encode-html
           #:decode-html
           #:html-character-reference-at
           #:html-named-character-reference
           #:html-parse-issue
           #:html-parse-issue-code
           #:html-parse-issue-position
           #:rle-runs
           #:expand-rle-runs
           #:percent-encode
           #:percent-decode
           #:percent-decode-octets
           #:decode-utf-8-strict
           #:+replacement-character+
           #:decode-utf-8-lenient
           #:decode-utf-8-chunk
           #:utf-8-sequence-length
           #:utf-8-incomplete-tail-length
           #:utf-8-decoder
           #:utf-8-decoder-p
           #:make-utf-8-decoder
           #:utf-8-decoder-feed
           #:utf-8-decoder-finish
           #:utf-8-decoder-byte
           #:utf-8-decoder-flush
           #:utf-8-decoder-pending
           #:utf-8-decoder-reset

           #:rfc4648-serdes-backend
           #:make-rfc4648-serdes-backend
           #:use-rfc4648-serdes-backend
           #:encoding-unknown-encoding-system
           #:encoding-unknown-encoding-load-error
           #:*auto-load-charsets*
           #:load-charsets
           #:load-charset-system
           #:find-encoding

           ;; Prefixed integers and the HPACK Huffman code (core system)
           #:encoding-truncated-input
           #:encoding-truncated-input-position
           #:encode-prefix-integer
           #:decode-prefix-integer
           #:hpack-huffman-encode
           #:hpack-huffman-decode
           #:hpack-huffman-encoded-length
           ;; LEB128 (core system)
           #:encode-uleb128
           #:encode-sleb128
           #:decode-uleb128
           #:decode-sleb128
           #:leb128-decode-error
           #:leb128-decode-error-position
           #:leb128-decode-error-bits
           #:leb128-too-long
           #:leb128-too-large
           #:leb128-truncated
           ;; Header compression conditions
           #:field-compression-error
           #:field-compression-error-code
           #:hpack-decode-error
           #:qpack-decompression-failed
           #:qpack-encoder-stream-error
           #:qpack-decoder-stream-error

           ;; encoding-protocol/hpack (RFC 7541)
           #:field-entry-size
           #:hpack-backend
           #:make-hpack-backend
           #:hpack-backend-max-table-size
           #:hpack-backend-huffman
           #:hpack-backend-max-string-length
           #:hpack-backend-table-size
           #:hpack-backend-entries
           #:hpack-change-table-size
           #:hpack-encode-fields
           #:hpack-decode-fields

           ;; encoding-protocol/qpack (RFC 9204)
           #:qpack-encoder
           #:make-qpack-encoder
           #:qpack-encoder-apply-settings
           #:qpack-encoder-set-capacity
           #:qpack-encoder-table-capacity
           #:qpack-encoder-max-table-capacity
           #:qpack-encoder-blocked-streams
           #:qpack-encoder-known-received-count
           #:qpack-encoder-huffman
           #:qpack-encoder-entries
           #:qpack-encode-field-section
           #:qpack-encoder-take-instructions
           #:qpack-encoder-receive
           #:qpack-decoder
           #:make-qpack-decoder
           #:qpack-decoder-max-table-capacity
           #:qpack-decoder-blocked-streams
           #:qpack-decoder-max-string-length
           #:qpack-decoder-insert-count
           #:qpack-decoder-entries
           #:qpack-decoder-receive
           #:qpack-decode-field-section
           #:qpack-decoder-cancel-stream
           #:qpack-decoder-take-instructions
           #:code-point-string
           #:string-code-points
           #:encoding-error-cause
           #:encoding-decode-error-source
           #:encoding-decode-error-position
           #:encode-utf-8
           #:utf-8-length
           #:make-text-stream
           #:text-stream
           #:text-stream-underlying
           #:text-stream-encoding
           #:incomplete-tail-length))

(in-package #:encoding-protocol)
