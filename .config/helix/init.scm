(require-builtin steel/process)
(require "steel/result")

(define (with-stdout-piped cmd)
  (set-piped-stdout! cmd)
  cmd)

(define (install-from-git url)
  (displayln "Installing: " url)
  (~> (command "forge" (list "pkg" "install" "--git" url))
      with-stdout-piped
      spawn-process
      Ok->value
      wait->stdout
      Ok->value
      displayln))

;; Require a module of a cog, and install the cog from git first if it is
;; missing, like use-package with :ensure t in Emacs.  A require at the top
;; level is resolved before anything runs, so evaluate it instead.
(define (require-cog module url)
  (with-handler (lambda (_)
                  (install-from-git url)
                  (eval (list 'require module)))
                (eval (list 'require module))))

(require-cog "vim-hx/init.scm" "https://github.com/mattwparas/vim.hx.git")
(eval '(set-vim-keybindings!))
