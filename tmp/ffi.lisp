(in-package :sl-user)

(sl-ffi:defun-js/async wait (seconds) "
  let machine = this;
  setTimeout(() => {
    machine.push('DONE');
    machine.process.resume();
  }, seconds * 1000);
")