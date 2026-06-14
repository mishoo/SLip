(in-package :sl-user)

(defun hello (name)
  (let ((message-foo #❰<div>Hello, ❰(let ((name name)) name)
                                     | string-capitalize❱!</div>❱))
    message-foo))

(defmacro fmt (val format)
  `(format nil ,format ,val))

#x❰<div class="foo">❰ pi | (fmt "~,5F") ❱</div>❱

"❰foo❱"
"❰foo❱"
#| ❰foo❱ |#

;; #❰foo ❰❱ bar❱

#(1 2 3)

#❰foo ❰1❱ ❰#❰bar❱❱ ❰(exp 2)❱ baz❱

(let ((code #j❰function crap() {
  // check this out
  let x = ❰pi
            | (fmt "~,2F")❱;
  let css = "❰#c❰
  .foo { background: red; }
  .bar { color: blue; }
  ❱❱";
  /foo/.test(x);
  return foo;
}❱))
  code)

#x❰<div class="piece fade-out" \
        data-index='❰to❱' \
        data-piece='❰promo-char❱'>
     Blah blah.
     This is some text.
   </div>❱

#❰<span>❱

#x❰<div class='foo'>
     <span-foo data-user="mak" class='bar'>
       <!-- check -->
       <script type='module'>
         function foo () {
           // bar
           return "❰(symbol-macrolet ((foo 1)
                                      (bar 9))
                      #❰❰(loop for i from 1 to 9
                               for j from i to 2
                               sum j)
                          | exp
                          | (fmt "~,5F")❱❱)❱";
         }
       </script>
     </span-foo>
   </div>❱

"</span>"
;; </span>

#❰</span>❱

(defun square (x) (* x x))

(print #❰❰(let ((foo 1)
                (bar 2))
            #❰foo ❰(+ foo bar)
                    | square
                    | exp❱ bar❱)❱❱)

(defmacro looping (tmpl &rest bindings)
  `(loop ,@bindings strcat ,tmpl))

(sl-ffi:defun-js trim (str) "return str.trim()")

#❰❰
    #x❰<div class="item-❰id❱">\
         ❰label | string-capitalize❱\
       </div>\n❱
    | (looping for label in '(foo bar baz)
               for id from 1)
    | trim
    ❱❱
