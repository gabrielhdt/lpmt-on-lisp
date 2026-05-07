(load "lpmt-on-lisp.asd")
(ql:quickload :lpmt-on-lisp/cli)
(sb-ext:save-lisp-and-die "bin/dk2lisp" :executable t
                                        :save-runtime-options t
                                        :toplevel #'cli:toplevel)
