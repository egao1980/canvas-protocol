(in-package #:canvas-protocol/tests)

;;; 0.9.0 (UN, cl-stack#1130): TREE and TREE-ITEM. No script: a branch opens
;;; and closes through <details>. Expected HTML is written with single quotes
;;; (DQ, HTML= in vocabulary-test.lisp).

(deftest-parametrize tree-item-html
    ((expected component)
     ;; a leaf
     ("<li role='treeitem'>a.lisp</li>" (tree-item "a.lisp"))
     ("<li role='treeitem'>a &lt; b</li>" (tree-item "a < b"))
     ("<li id='n1' role='treeitem' aria-selected='true' lang='en'>a.lisp</li>"
      (tree-item "a.lisp" :selected t :id "n1" :attrs '(:lang "en")))
     ;; a leaf has nothing to open: OPEN is ignored
     ("<li role='treeitem'>a.lisp</li>" (tree-item "a.lisp" :open t))
     ("<li role='treeitem'>a.lisp</li>" (tree-item "a.lisp" :children nil))
     ;; a branch
     ("<li role='treeitem' aria-expanded='false'><details><summary>src</summary><ul role='group'><li role='treeitem'>a.lisp</li></ul></details></li>"
      (tree-item "src" :children (list (tree-item "a.lisp"))))
     ("<li id='n2' role='treeitem' aria-expanded='true' aria-selected='true' lang='en'><details open=''><summary>src</summary><ul role='group'><li role='treeitem'>a.lisp</li><li role='treeitem' aria-selected='true'>b.lisp</li></ul></details></li>"
      (tree-item "src" :children (list (tree-item "a.lisp") (tree-item "b.lisp" :selected t))
                       :open t :selected t :id "n2" :attrs '(:lang "en")))
     ;; branches nest
     ("<li role='treeitem' aria-expanded='true'><details open=''><summary>a</summary><ul role='group'><li role='treeitem' aria-expanded='false'><details><summary>b</summary><ul role='group'><li role='treeitem'>c</li></ul></details></li></ul></details></li>"
      (tree-item "a" :open t
                     :children (list (tree-item "b" :children (list (tree-item "c")))))))
  (html= expected component))

(deftest-parametrize tree-html
    ((expected component)
     ("<ul role='tree'></ul>" (tree nil))
     ("<ul role='tree'><li role='treeitem'>a</li><li role='treeitem' aria-selected='true'>b</li></ul>"
      (tree (list (tree-item "a") (tree-item "b" :selected t))))
     ("<ul id='files' role='tree' aria-label='Files' aria-multiselectable='true' lang='en'><li role='treeitem'>a</li></ul>"
      (tree (list (tree-item "a")) :label "Files" :multiple t :id "files" :attrs '(:lang "en")))
     ("<ul role='tree' aria-label='Files'><li role='treeitem' aria-expanded='true'><details open=''><summary>src</summary><ul role='group'><li role='treeitem'>a.lisp</li></ul></details></li><li role='treeitem'>README.md</li></ul>"
      (tree (list (tree-item "src" :open t :children (list (tree-item "a.lisp")))
                  (tree-item "README.md"))
            :label "Files"))
     ("<ul role='tree' aria-multiselectable='true'><li role='treeitem'>a</li></ul>"
      (tree (list (tree-item "a")) :multiple t)))
  (html= expected component))

(deftest-parametrize tree-checks
    ((what thunk)
     ("tree item a string" (lambda () (tree '("a"))))
     ("tree item a node" (lambda () (tree (list (el :li nil "a")))))
     ("tree item another component" (lambda () (tree (list (tree-item "a") (badge "b")))))
     ("tree items not a list" (lambda () (tree "ab")))
     ("tree items a tree-item, not a list" (lambda () (tree (tree-item "a"))))
     ("tree-item child a string" (lambda () (tree-item "a" :children '("b"))))
     ("tree-item child a node" (lambda () (tree-item "a" :children (list (el :li nil "b")))))
     ("tree-item children not a list" (lambda () (tree-item "a" :children "b")))
     ("tree-item children a tree-item, not a list"
      (lambda () (tree-item "a" :children (tree-item "b"))))
     ("tree id not a string" (lambda () (tree nil :id 42)))
     ("tree-item id not a string" (lambda () (tree-item "a" :id 42))))
  (ok (signals (setf *un-sink* (funcall thunk)) 'canvas-error) what))

(deftest tree-readers
  (let* ((leaf (tree-item "a.lisp" :selected t))
         (kids (list leaf))
         (branch (tree-item "src" :children kids :open t))
         (items (list branch))
         (tr (tree items :label "Files" :multiple t)))
    (ok (typep tr 'container-component))
    (ok (typep branch 'container-component))
    (ok (typep leaf 'container-component))
    (ok (eq items (component-children tr)))
    (ok (eq kids (component-children branch)))
    (ok (null (component-children leaf)))
    (ok (equal "Files" (tree-label tr)))
    (ok (tree-multiple-p tr))
    (ok (equal "src" (tree-item-label branch)))
    (ok (tree-item-open-p branch))
    (ok (not (tree-item-selected-p branch)))
    (ok (tree-item-selected-p leaf))
    (ok (not (tree-item-open-p leaf))))
  (ok (null (tree-label (tree nil))))
  (ok (not (tree-multiple-p (tree nil))))
  (ok (signals (setf *un-sink* (tree nil :attrs '(:onclick "x"))) 'canvas-csp-error)))
