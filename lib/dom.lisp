(defpackage :dom
  (:use :sl :ffi)
  (:shadow #:class-name)
  (:export #:document #:document-element
           #:create-document-fragment
           #:element #:elementp #:node #:nodep
           #:from-html #:append-to #:prepend-to #:remove-element #:insert-before #:insert-after
           #:remove-after
           #:replace-children #:replace-with
           #:has-animations
           #:first-child #:first-element-child #:last-child #:last-element-child
           #:next-sibling #:next-element-sibling
           #:previous-sibling #:previous-element-sibling
           #:parent-element #:closest
           #:inner-html #:inner-text #:checked #:value
           #:create-element
           #:add-class #:remove-class #:toggle-class #:has-class #:class-name
           #:dataset
           #:query #:query-all #:do-query #:matches
           #:on-event #:off-event #:with-events #:done-events
           #:prevent-default #:stop-propagation #:stop-immediate-propagation
           #:shift-key #:ctrl-key #:alt-key #:meta-key
           #:scroll-into-view
           #:bounding-client-rect
           #:trigger-reflow
           #:clipboard-write-text
           #:offset-width #:offset-height #:offset-left #:offset-top #:offset-parent
           #:client-width #:client-height #:client-left #:client-top
           #:scroll-left #:scroll-top #:scroll-width #:scroll-height
           #:focus
           #:key #:client-x #:client-y
           #:trigger
           #:make-dialog
           #:close-dialog
           #:load-css
           #:style
           #:esc))

(in-package :dom)

(defconstant document ((lambda-js () "return document")))
(defconstant document-element ((lambda-js () "return document.documentElement")))

(defmacro define-simple-getter (name prop)
  `(defun-js ,name (element)
     ,(format nil "return element.~A" prop)))

(defmacro define-simple-accessor (name prop)
  `(let ((accessor (lambda-js (element value) ,(format nil "
  if (arguments.length === 1) return element.~A;
  return element.~A = value;
" prop prop))))
     (defun ,name (element)
       (funcall accessor element))
     (defun (setf ,name) (value element)
       (funcall accessor element value))))

(defun-js elementp (thing) "return thing instanceof Element")

(defun-js nodep (thing) "return thing instanceof Node")

(deftype element ()
  '(satisfies elementp))

(deftype node ()
  '(satisfies nodep))

(defun-js from-html (html) "
  let div = document.createElement('div');
  div.innerHTML = html.trim();
  if (div.childNodes.length > 1) {
    let range = document.createRange();
    range.selectNodeContents(div);
    return range.extractContents();
  }
  return div.firstChild;
")

(defun-js append-to (parent child)
  "return parent.appendChild(child)")

(defun-js prepend-to (parent child)
  "return parent.insertBefore(child, parent.firstChild)")

(defun-js remove-element (element)
  "return element.remove()")

(defun-js remove-after (anchor) "
  let node = anchor.nextSibling;
  while (node) {
    let next = node.nextSibling;
    node.remove();
    node = next;
  }
")

(defun-js insert-before (anchor new-node)
  "return anchor.before(new_node)")

(defun-js insert-after (anchor new-node)
  "return anchor.after(new_node)")

(defun-js replace-with (element replacement)
  "return element.replaceWith(replacement)")

(defun-js replace-children (element &rest replacement)
  "return element.replaceChildren(...LispCons.toArray(replacement))")

(define-simple-getter first-child "firstChild")
(define-simple-getter first-element-child "firstElementChild")
(define-simple-getter last-child "lastChild")
(define-simple-getter last-element-child "lastElementChild")
(define-simple-getter next-sibling "nextSibling")
(define-simple-getter next-element-sibling "nextElementSibling")
(define-simple-getter previous-sibling "previousSibling")
(define-simple-getter previous-element-sibling "previousElementSibling")
(define-simple-getter parent-element "parentElement")

(defun-js closest (element selector)
  "return element.closest(selector)")

(defun-js query (container selector)
  "return (container || document).querySelector(selector)")

(defun-js query-all (container selector)
  "return LispCons.fromArray((container || document).querySelectorAll(selector))")

(defmacro do-query ((element container selector) &body body)
  `(dolist (,element (query-all ,container ,selector))
     ,@body))

(defun-js matches (element selector)
  "return element.matches(selector)")

(defun-js create-element (nodename)
  "return document.createElement(nodename)")

(defun-js add-class (element cls)
  "element.classList.add(cls)")

(defun-js remove-class (element cls)
  "element.classList.remove(cls)")

(defun-js has-class (element cls)
  "return element.classList.contains(cls)")

(defun-js toggle-class (element cls &optional (condition nil condition-passed-p)) "
  if (condition_passed_p) {
    return element.classList.toggle(cls, condition);
  } else {
    return element.classList.toggle(cls);
  }
")

(define-simple-accessor class-name "className")

(defun-js has-animations (element)
  "return element.getAnimations({ subtree: true }).length > 0")

(defun-js %dataset-get (element key) "
  return element.dataset[key];
")

(defun-js %dataset-set (value element key) "
  if (value === false) return delete element.dataset[key], false;
  return element.dataset[key] = value;
")

(defun dataset (element key)
  (when (symbolp key)
    (setf key (%:%js-camelcase-name key)))
  (%dataset-get element key))

(define-compiler-macro dataset (&whole form element key)
  (multiple-value-bind (const? key) (%:constant-value key)
    (when const?
      (cond
        ((symbolp key)
         (return-from dataset
           `(%dataset-get ,element ,(%:%js-camelcase-name key))))
        (t
         (return-from dataset
           `(%dataset-get ,element ,(string key)))))))
  form)

(defun (setf dataset) (value element key)
  (when (symbolp key)
    (setf key (%:%js-camelcase-name key)))
  (%dataset-set value element key))

(define-compiler-macro (setf dataset) (&whole form value element key)
  (multiple-value-bind (const? key) (%:constant-value key)
    (when const?
      (cond
        ((symbolp key)
         (return-from dataset
           `(%dataset-set ,value ,element ,(%:%js-camelcase-name key))))
        (t
         (return-from dataset
           `(%dataset-set ,value ,element ,(string key)))))))
  form)

(define-simple-accessor checked "checked")
(define-simple-accessor value "value")
(define-simple-accessor inner-html "innerHTML")
(define-simple-accessor inner-text "innerText")
(define-simple-accessor outer-html "outerHTML")
(define-simple-getter trigger-reflow "offsetWidth")
(define-simple-getter offset-width "offsetWidth")
(define-simple-getter offset-height "offsetHeight")
(define-simple-getter offset-left "offsetLeft")
(define-simple-getter offset-top "offsetTop")
(define-simple-getter offset-parent "offsetParent")
(define-simple-getter client-width "clientWidth")
(define-simple-getter client-height "clientHeight")
(define-simple-getter client-left "clientLeft")
(define-simple-getter client-top "clientTop")
(define-simple-accessor scroll-left "scrollLeft")
(define-simple-accessor scroll-top "scrollTop")
(define-simple-getter scroll-width "scrollWidth")
(define-simple-getter scroll-height "scrollHeight")

(defun-js bounding-client-rect (el &optional relative-to) "
  let box = el.getBoundingClientRect();
  box = {
    left: box.left,
    top: box.top,
    right: box.right,
    bottom: box.bottom,
    width: box.width,
    height: box.height,
  };
  if (relative_to) {
    let rel = relative_to.getBoundingClientRect();
    box.left -= rel.left;
    box.right -= rel.left;
    box.top -= rel.top;
    box.bottom -= rel.top;
  }
  return new Values([ box.left, box.top, box.width, box.height, box.right, box.bottom ]);
")

(defun-js %style-get (element prop) "
  return window.getComputedStyle(element).getPropertyValue(prop);
")

(defun-js %style-set (value element prop) "
  if (value === false) {
    element.style.removeProperty(prop);
  } else {
    element.style.setProperty(prop, value);
  }
  return value;
")

(defun style (element prop)
  (when (symbolp prop)
    (setf prop (string-downcase (symbol-name prop))))
  (%style-get element prop))

(define-compiler-macro style (&whole form element prop)
  (multiple-value-bind (const? prop) (%:constant-value prop)
    (when const?
      (return-from style
        `(%style-get ,element ,(string-downcase prop)))))
  form)

(defun (setf style) (value element prop)
  (when (symbolp prop)
    (setf prop (string-downcase (symbol-name prop))))
  (%style-set value element prop))

(define-compiler-macro (setf style) (&whole form value element prop)
  (multiple-value-bind (const? prop) (%:constant-value prop)
    (when const?
      (return-from style
        `(%style-set ,value ,element ,(string-downcase prop)))))
  form)

(defun-js scroll-into-view (element &key (block "nearest") (inline "nearest"))
  "element.scrollIntoView({ block, inline })")

(defun-js focus (element)
  "return element.focus()")

(defun-js on-event (element event-name
                            &key
                            capture
                            once
                            passive
                            selector
                            process
                            (signal event-name)) "
  let handler = ev => {
    let target = ev.target;
    if (!selector) {
      LispProcess.sendmsg(process || this.process, signal, [ target, ev ]);
      return;
    }
    while (target instanceof Element) {
      if (target.matches(selector)) {
        LispProcess.sendmsg(process || this.process, signal, [ target, ev ]);
        return;
      }
      target = target.parentElement;
    }
  };
  element.addEventListener(event_name, handler, { capture, once, passive });
  return handler;
")

(defun-js off-event (element event-name handler &key capture)
  "element.removeEventListener(event_name, handler, { capture })")

(defmacro with-events ((element &rest events) &body body)
  (let ((el (gensym "element"))
        (handlers (mapcar (lambda (ev) (gensym (car ev))) events)))
    `(let* ((,el ,element)
            ,@(mapcar (lambda (handler ev)
                        `(,handler (on-event ,el ,@ev)))
                      handlers events))
       (flet ((done-events ()
                ,@(mapcar (lambda (handler ev)
                            `(off-event ,el ,(car ev) ,handler
                                        ,@(aif (getf (cdr ev) :capture)
                                               `(:capture ,it))))
                          handlers events)))
         (unwind-protect
             (progn ,@body)
           (done-events))))))

(defun-js prevent-default (event) "return event.preventDefault()")
(defun-js stop-propagation (event) "return event.stopPropagation()")
(defun-js stop-immediate-propagation (event) "return event.stopImmediatePropagation()")
(define-simple-getter shift-key "shiftKey")
(define-simple-getter alt-key "altKey")
(define-simple-getter ctrl-key "ctrlKey")
(define-simple-getter meta-key "metaKey")

(defun-js clipboard-write-text (text) "
  try {
    navigator.clipboard.writeText(text);
    return true;
  }
  catch(ex) {
    return false;
  }
")

(define-simple-getter client-x "clientX")
(define-simple-getter client-y "clientY")

(defun-js key (event) "return event.key === ' ' ? 'Space' : event.key")

(defun-js trigger (element event-name &key data bubbles cancelable composed) "
  let event = new Event(event_name, { bubbles, cancelable, composed });
  if (data !== false) event.data = data;
  element.dispatchEvent(event);
")

(defun-js load-css (url) "
  let link = document.querySelector('link[data-url=\"' + url + '\"]');
  if (!link) {
    link = document.createElement('link');
    link.dataset.url = url;
    link.rel = 'stylesheet';
    link.type = 'text/css';
    document.querySelector('head').appendChild(link);
  }
  link.href = url + '?kc=' + Date.now();
")

;;; this is for ide/Ymacs
(defun-js make-dialog (width height &key content class-name) "
  let dlg = YMACS.makeDialog({
    width, height, content,
    closable: true,
    draggable: content?.querySelector('._drag-dialog'),
    resizable: true,
  });
  if (class_name) dlg.addClass(class_name);
  let el = dlg.getElement();
  el.tabIndex = 1;
  return el;
")

(defun-js close-dialog (dlg)
  "dlg._ymacs_object.close()")

(defun esc (str)
  (%:%html-escape str))

(define-compiler-macro esc (str)
  `(%:%html-escape ,str))
