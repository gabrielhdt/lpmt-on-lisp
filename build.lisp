(ql:quickload "lpmt-on-lisp/dk-compat")
(sb-ext:save-lisp-and-die "bin/dk2lisp" :executable t
                                        :save-runtime-options t
                                        :toplevel #'cli:toplevel)
