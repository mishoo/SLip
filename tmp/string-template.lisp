(in-package :sl-user)

(defun hello (name)
  (let ((message-foo #❰<div>Hello, ❰(let ((name name)) name) |
                      string-capitalize❱!</div>❱))
    message-foo))

(defmacro fmt (val format)
  `(format nil ,format ,val))

#❰<div class="foo">❰pi | (fmt "~,5F")❱</div>❱

"❰foo❱"
"❰foo❱"
#| ❰foo❱ |#

#(1 2 3)

#❰
<div class='foo'>
  <span-foo data-user="mak" class='bar'>
    <!-- check -->
    <script type='module'>
      function foo () {
        // bar
        return ❰(symbol-macrolet ((foo 1)
                                  (bar 2))
                  #❰❰(+ foo bar)❱❱)❱;
      }
    </script>
  </span-foo>
</div>
❱

(defun square (x) (* x x))

(print #❰❰(let ((foo 1)
                (bar 2))
            #❰foo ❰(+ foo bar) | square❱ bar❱)❱❱)

(let)
