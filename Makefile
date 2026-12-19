EMACS ?= emacs
SRCS = markdown-table-widget-parse.el \
       markdown-table-widget-layout.el \
       markdown-table-widget.el
ELCS = $(SRCS:.el=.elc)

.PHONY: all compile test checkdoc clean

all: compile test

compile: $(ELCS)

%.elc: %.el
	$(EMACS) -Q --batch -L . \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $<

test: compile
	$(EMACS) -Q --batch -L . -L test \
	  -l markdown-table-widget-test \
	  -f ert-run-tests-batch-and-exit

checkdoc:
	$(EMACS) -Q --batch -L . --eval "\
	  (progn \
	    (require 'checkdoc) \
	    (let ((failed nil)) \
	      (dolist (f '($(patsubst %,\"%\",$(SRCS)))) \
	        (with-current-buffer (find-file-noselect f) \
	          (checkdoc-current-buffer t))) \
	      (when-let* ((buf (get-buffer \"*Style Warnings*\"))) \
	        (with-current-buffer buf \
	          (when (string-match-p \"\\.el:[0-9]+:\" (buffer-string)) \
	            (princ (buffer-string)) \
	            (setq failed t)))) \
	      (when failed (kill-emacs 1))))"

clean:
	rm -f $(ELCS)
