#!/bin/sh

# Exports README.org and TTEM.org to HTML.
# Requires Emacs, htmlize and org-html-themes submodule.
# Set HTMLIZE_DIR to the directory with htmlize.el unless Emacs finds it itself.

DIR=$(pwd)
HTMLIZE_DIR=${HTMLIZE_DIR:-}

if [ -n "$HTMLIZE_DIR" ]; then
	LOAD_PATH="-L $HTMLIZE_DIR"
else
	LOAD_PATH=""
fi

emacs -Q --batch $LOAD_PATH \
	--eval \
	"(progn
     (package-initialize)
     (require 'htmlize)
     (setq org-confirm-babel-evaluate nil)
     (mapc (lambda (file)
            (find-file (expand-file-name file \"$DIR\"))
            (org-html-export-to-html)
            (kill-buffer)) '(\"README.org\" \"TTEM.org\")))"
