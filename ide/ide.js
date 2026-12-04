//----------------------------
// This is a mess that works.
//----------------------------

import { LispCons } from "../js/list.js";
import { LispSymbol, LispProcess } from "../js/types.js";
import { Ymacs, Ymacs_Keymap, Ymacs_Buffer,
         Ymacs_Interactive, Ymacs_Tokenizer,
         Ymacs_Lang_Lisp, Ymacs_BaseLang,
         Ymacs_Exception } from
//"../../ymacs/src/index.js";
"./ymacs/ymacs.mjs";

function MACHINE() {
    return window.MACHINE;
}

var WEBDAV_ROOT = "./";
var HISTORY_KEY = ".slip-repl-history";

function webdav_url(filename) {
    return WEBDAV_ROOT + filename + "?killCache=" + Date.now();
};

Ymacs_Keymap.get("emacs").defineKeys({
    "C-\\"    : "switch_to_buffer",
    "C-z"     : "switch_to_buffer",
    "M-,"     : "sl_xref_back_history",
    "s-d"     : "sl_focus_dialog",
});

function webdav_load(filename, cont) {
    filename = THE_EDITOR.fs_normalizePath(filename);
    var xhr = new XMLHttpRequest();
    xhr.open("GET", webdav_url(filename), true);
    xhr.onreadystatechange = function() {
        if (xhr.readyState === 4) {
            if (xhr.status === 200) {
                cont(false, xhr.responseText);
            } else {
                cont(true);
            }
        }
    };
    xhr.send(null);
};

function webdav_save(filename, content, cont) {
    filename = THE_EDITOR.fs_normalizePath(filename);
    var xhr = new XMLHttpRequest();
    xhr.open("PUT", webdav_url(filename), true);
    xhr.onreadystatechange = function() {
        if (xhr.readyState === 4) {
            if (xhr.status >= 200 && xhr.status < 300) {
                cont(false);
            } else {
                cont(true);
            }
        }
    };
    xhr.send(content);
};

const EMBEDDED_EXP = {};

class Sublang_String extends Ymacs_BaseLang {
    read() {
        this.t("string");
    }
}

class Lang_SLip extends Ymacs_Lang_Lisp {
    OPEN_PAREN = {
        "(" : ")",
        "{" : "}",
        "[" : "]",
        "«" : "»",
    };
    CLOSE_PAREN = {
        ")" : "(",
        "}" : "{",
        "]" : "[",
        "»" : "«",
    };

    constructor(...args) {
        super(...args);
        this._plain = new Sublang_String({
            stream: this._tok.stream,
            tok: this._tok
        });
        this._mode = new LispCons(this, false);
        this._html = this._tok.getLanguage("html", { addClass: "submode" });
        this._css = this._tok.getLanguage("css", { addClass: "submode" });
        this._js = this._tok.getLanguage("js", { addClass: "submode" });
        Object.assign(this._html.OVERRIDE_VARS, {
            syntax_comment_multi: null,
            syntax_comment_line: {
                rx: /[^\S\r\n]*\\;+ ?/ygu,
                ch: "\\;"
            },
        });
    }

    get passedParens() {
        return [
            ...super.passedParens,
            ...this._html.passedParens,
            ...this._css.passedParens,
            ...this._js.passedParens,
            ...this._plain.passedParens,
        ];
    }

    mode() {
        return this._mode.car;
    }

    upperMode() {
        return this._mode.cdr?.car;
    }

    pushMode(m) {
        this._mode = new LispCons(m, this._mode);
    }

    popMode() {
        if (this._mode.cdr) {
            this._mode = this._mode.cdr;
        }
    }

    forgetState(opts) {
        this._plain.forgetState(opts);
        this._html.forgetState(opts);
        this._js.forgetState(opts);
        this._css.forgetState(opts);
        super.forgetState(opts);
        this._mode = new LispCons(this, false);
    }

    copy() {
        let _super = super.copy();
        let _html = this._html.copy();
        let _css = this._css.copy();
        let _js = this._js.copy();
        let _plain = this._plain.copy();
        let _mode = this._mode;
        return () => {
            let self = _super();
            self._html = _html();
            self._css = _css();
            self._js = _js();
            self._plain = _plain();
            self._mode = _mode;
            return self;
        };
    }

    readCustom() {
        if (this.mode() === this) {
            let s = this._stream, m;
            if ((m = s.lookingAt(/^#[0-9]*([jxc]?)❰/i))) {
                let hint = m[1].toUpperCase();
                this.pushInParen(m[0], "string-starter");
                this.pushMode(hint === "X" ? this._html
                              : hint === "J" ? this._js
                              : hint === "C" ? this._css
                              : this._plain);
                return true;
            }
            if (s.lookingAt("❱")) {
                this.popInParen("❰", 1, "negation");
                if (this._formStack.cdr.car === EMBEDDED_EXP) {
                    this._formLen = this.popFormStack();
                    this.popFormStack();
                    this.popMode();
                }
                return true;
            }
            if (this._formStack.cdr.car === EMBEDDED_EXP) {
                if (s.lookingAt("|")) {
                    this.t("negation", 1);
                    return true;
                }
            }
            return super.readCustom();
        }
        return this.mode().readCustom();
    }

    next() {
        let s = this._stream, m;
        if (this.mode() !== this) {
            if (s.lookingAt("\\;")) {
                this.mode().readCommentLine(/^\\;+/);
                return;
            } else if (s.lookingAt("\\")) {
                this.t("negation");
                if ((m = s.lookingAt(/^[n]/))) {
                    this.t("negation", m[0].length);
                } else if ((m = s.lookingAt(/^;.*/))) {
                    this.t("comment", m[0].length);
                } else {
                    this.mode().next();
                }
                return;
            }
            if (s.lookingAt("❱")) {
                this.popInParen(/^#[0-9]*[jxc]?❰$/i, 1, "string-stopper");
                this.popMode();
                return;
            }
            if (s.lookingAt("❰")) {
                this.pushInParen("❰", "negation");
                this.pushFormStack(EMBEDDED_EXP);
                this.pushFormStack(this._formLen);
                this._formLen = 0;
                this.pushMode(this);
                return;
            }
        }
        this.mode() === this ? super.next() : this.mode().next();
    }

    indentation() {
        if (this.mode() === this) {
            if (this._formStack.cdr.car === EMBEDDED_EXP) {
                let c1 = this._inParens?.car?.c1;
                if (c1 != null) return c1 + this.indent_level();
            }
            return super.indentation();
        } else {
            return this.mode().indentation();
        }
    }
}

Ymacs_Tokenizer.define("sl_lisp", (stream, tok, options = {}) =>
    new Lang_SLip({ stream, tok, sl_mode: true, ...options }));

class Repl_Tokenizer extends Lang_SLip {
    forgetState() {
        super.forgetState({ leaveParens: true });
    }
    copy() {
        let s = this._stream;
        let buffer = s.buffer;
        let m = buffer.getq("sl_repl_marker");
        let rc = buffer._positionToRowCol(m);
        if (s.line === rc.row) {
            // when we reached the current prompt line, reset state.
            this.forgetState();
        }
        return super.copy();
    }
    readCustom() {
        let s = this._stream, m;
        if (s.col === 0 && (m = s.lookingAt(/^[^<\s,'`]+?>/))) {
            this.t("type sl-prompt", m[0].length);
            this.newArg();
            return true;
        }
        if (s.col === 0 && (m = s.lookingAt(/^!(WARN|ERROR):/))) {
            this.t("sl-error", m[0].length);
            this.newArg();
            return true;
        }
        return super.readCustom();
    }
}

Ymacs_Tokenizer.define("sl_lisp_repl", (stream, tok, options = {}) =>
    new Repl_Tokenizer({ stream, tok, sl_mode: true, ...options }));

let Ymacs_Keymap_SL = Ymacs_Keymap.define("slip", {
    "C-c C-c && C-M-x"                      : "sl_eval_sexp",
    "C-c C-k"                               : "sl_compile_file",
    "C-c C-r"                               : "sl_eval_region",
    "C-c M-o && C-c Delete && C-c C-Delete" : "sl_clear_output",
    "C-c Enter && s-m"                      : "sl_macroexpand_1",
    "C-c M-m && S-s-m"                      : "sl_macroexpand_all",
    "M-q"                                   : "sl_indent_sexp",
    "S-M-q"                                 : "fill_paragraph",
    "S-Tab"                                 : "sl_complete_symbol",
    //"Tab"                                   : "sl_complete_symbol_indent",
    "M-."                                   : "sl_xref_symbol",
});

let PENDING_COMMANDS = {};
let REQ_ID = 0;

function handle_lisp_response(req_id, what, value) {
    var v = PENDING_COMMANDS[req_id];
    delete PENDING_COMMANDS[req_id];
    if (v) {
        v.handler(value, what, req_id);
    }
};

function handle_lisp_notification(what, value) {
    var buf = get_repl_buffer();
    switch (what.toUpperCase()) {
      case "MESSAGE":
        buf.cmd("sl_lisp_notify_message", value);
        break;
      case "ERROR":
        buf.cmd("sl_lisp_notify_message", "!ERROR: " + value);
        //THE_EDITOR.getActiveBuffer().signalError(value);
        break;
      case "WARNING":
        buf.cmd("sl_lisp_notify_message", "!WARN: " + value);
        //THE_EDITOR.getActiveBuffer().signalError(value);
        break;
    }
};

class Ymacs_SL extends Ymacs {
    constructor(...args) {
        super(...args);
        this.addEventListener({
            onLispResponse: handle_lisp_response,
            onLispNotify: handle_lisp_notification
        });
        document.addEventListener("ymacs-reset-local-storage", ev => {
            this.ls_store = ev.store;
        });
    }
    sl_log(thing) {
        if (typeof thing != "string")
            thing = MACHINE().dump(thing);
        sl_log(thing);
        return false;
    }
    run_lisp(what, ...args) {
        args.unshift(++REQ_ID);
        if (args.at(-1) instanceof Function) {
            var handler = args.pop();
            PENDING_COMMANDS[REQ_ID] = {
                time: Date.now(),
                args: args,
                handler: handler
            };
        }
        var thread = MACHINE().eval_string("YMACS", "*THREAD*");
        LispProcess.sendmsg(thread, what, args);
    }
    ls_set(src) {
        super.ls_set(src);
        let event = new Event("slip-reset-local-storage");
        event.store = src;
        document.dispatchEvent(event);
    }
    fs_getFileContents(name, nothrow, cont) {
        name = this.fs_normalizePath(name);
        let code = this.ls_getFileContents(name, true);
        if (code == null) {
            webdav_load(name, (error, code) => {
                if (error) {
                    code = false;
                } else {
                    //this.ls_setFileContents(name, code);
                }
                cont(code, code);
            });
        } else {
            return cont(code, code);
        }
    }
    fs_setFileContents(name, code, stamp, cont) {
        name = this.fs_normalizePath(name);
        super.fs_setFileContents(name, code, null, (stamp) => {
            if (stamp) {
                webdav_save(name, code, (error) => {
                    if (error) {
                        console.log(`Saving ${name} via webdav failed; it was saved in localStorage. Continuing...`);
                    }
                });
                cont(stamp);
            } else {
                cont(null);
            }
        });
    }
    setColorTheme(theme, nosave = false) {
        if (!nosave) {
            localStorage.setItem(".slip-theme", JSON.stringify(theme));
        }
        return super.setColorTheme(theme);
    }
    toggleBarCursor(nosave = false) {
        super.toggleBarCursor();
        if (!nosave) {
            let is_block = this.hasClass("Ymacs-cursor-block");
            localStorage.setItem(".slip-bar-cursor", JSON.stringify(!is_block));
        }
    }
}

function flash_region(buffer, begin, end) {
    var s = buffer._positionToRowCol(begin);
    var e = buffer._positionToRowCol(end);
    buffer.setOverlay("flash-code", {
        line1: s.row, col1: s.col,
        line2: e.row, col2: e.col
    });
    setTimeout(function(){
        buffer.deleteOverlay("flash-code");
    }, 333);
};

function find_toplevel_sexp(buffer, blink, noerror) {
    var p = buffer.cmd("sl_lisp_make_quick_parser");
    p.parse(buffer.point());
    var exp = p.cont_exp();
    while (exp && exp.parent && exp.parent.parent) {
        exp = exp.parent;
    }
    if (exp.type === "caret" && exp.parent && !exp.parent.parent) {
        exp = exp.parent.value[exp.index + 1] || exp.parent.value[exp.index - 1];
    }
    if (exp == null || !exp.parent) {
        if (!noerror)
            throw new Ymacs_Exception("Can't figure out toplevel expression");
        return null;
    }
    if (exp.partial) throw new Ymacs_Exception("Incomplete toplevel expression");
    if (blink) {
        flash_region(buffer, exp.start, exp.end);
    }
    return [ exp.start, exp.end, exp ];
};

function find_in_package(buffer, start) {
    return buffer.cmd("save_excursion", function(){
        this.cmd("goto_char", start);
        if (this.cmd("search_backward", "(in-package")) {
            var a = this.point();
            var txt = this.cmd("buffer_substring", 0, a);
            if (/(^|\n)\s*$/.test(txt)) {
                if (this.cmd("search_forward", ")")) {
                    var b = this.point();
                    return this.cmd("buffer_substring", a, b);
                }
            }
        }
    });
};

function find_package(buffer, start) {
    if (buffer.getq("sl_repl_history")) {
        // for the REPL buffer, return null so that it
        // uses the current REPL package.
        return false;
    }
    if (start == null) start = buffer.point();
    var pak = find_in_package(buffer, start);
    if (pak) try {
        var exp = MACHINE().read(false, pak)[0];
        pak = exp.cdr.car;
        if (typeof pak === "string") return pak;
        if (LispSymbol.is(pak)) return pak.name;
    } catch(ex) {};
    return buffer.getq("sl_package") || false;
};

function sl_log(txt, { newline = true } = {}) {
    let output = get_repl_buffer();
    let m = output.getq("sl_repl_marker");
    output.preventUpdates();
    output._saveExcursion(() => {
        output.cmd("goto_char", m);
        output.cmd("beginning_of_line");
        output._disableUndo(() => {
            output.cmd("insert", txt);
            if (newline) {
                output.cmd("newline");
            }
        });
    });
    output.forAllFrames(function(frame){
        frame.ensureCaretVisible();
        frame.redrawModelineWithTimer();
    });
    output.resumeUpdates();
    output.tokenizer.start();
};

function macroexpand(mexp_func, compmacs, point) {
    var code = this._bufferSubstring(point);
    var pak = find_package(this);
    try {
        var tmp = MACHINE().read(pak, code);
    } catch (ex) {
        throw new Ymacs_Exception(`Couldn't read Lisp expression starting at point`);
    }
    let expr = this.cmd("buffer_substring", point, point + tmp[1]);
    this.ymacs.run_lisp(mexp_func, pak, expr, !!compmacs, (ret) => {
        let buf = get_macroexpand_buffer(pak);
        if (buf === this) {
            buf.cmd("save_excursion", () => {
                buf.cmd("kill_sexp");
                let begin = buf.point();
                buf.cmd("insert", ret);
                buf.cmd("indent_region", begin, buf.point());
            }, true);
        } else {
            buf.setCode(ret);
        }
    });
}

Ymacs_Buffer.newCommands({
    mode_from_name: function(name) {
        if (!name) name = this.name;
        var ext = (/\.[^.]+$/.exec(name) || [""])[0];
        switch (ext) {
          case ".css":
            return "css";
          case ".js":
          case ".fasl":
            return "javascript";
          case ".lisp":
            return "sl";
          case ".scm":
          case ".el":
            return "lisp";
          case ".md":
            return "markdown";
          case ".xml":
            return "xml";
          case ".html":
            return "html";
          case ".twig":
            return "twig_html";
        }
        return null;
    },
    sl_get_repl_buffer: get_repl_buffer,
    sl_log: sl_log,
    sl_get_symbol: function(pos){
        var p = this.cmd("sl_lisp_make_quick_parser");
        p.parse(pos);
        var expr = p.cont_exp();
        if (expr && expr.type === "caret")
            expr = expr.parent.value[expr.index + 1];
        if (expr && (expr.type === "symbol" || expr.type === "function"))
            return expr;
    },
    sl_repl_eval_or_copy_sexp: Ymacs_Interactive("d", function(point){
        var m = this.getq("sl_repl_marker").getPosition();
        if (point >= m) {
            this.cmd("sl_repl_eval");
        } else if (point < m) {
            let rc = this._positionToRowCol(point);
            let mc = this._positionToRowCol(m);
            if (rc.row < mc.row) {
                let [begin, end, exp] = find_toplevel_sexp(this, false, true);
                if (exp?.type !== "comment" && point >= begin && point <= end) {
                    set_repl_input(this, this.cmd("buffer_substring", begin, end));
                    this.cmd("goto_char", m + end - begin);
                }
            }
        }
    }),
    sl_repl_beginning_of_input: Ymacs_Interactive("d", function(point){
        var m = this.getq("sl_repl_marker").getPosition();
        if (this._positionToRowCol(point).row === this._positionToRowCol(m).row)
            this.cmd("goto_char", m);
        else this.cmd("beginning_of_indentation_or_line");
    }),
    sl_xref_symbol: Ymacs_Interactive("d", function(point){
        var sym = this.cmd("sl_get_symbol", point);
        if (sym) {
            var debug = null;
            try {
                debug = MACHINE().eval_string(
                    find_package(this),
                    "(%:%get-symbol-xref '" + sym.value + ")"
                );
            } catch(ex) {};
            if (debug) debug = [...debug];
            if (!debug?.length)
                throw new Ymacs_Exception("No xref information for symbol " + sym.value);
            let goto = index => {
                var history = this.getq("sl_xref_history");
                history.push({ buffer: this.name, point: point });
                var stuff = debug[index];
                var filename = stuff[1];
                var position = stuff[2];
                var ymacs = this.ymacs;
                var buf = ymacs.getBuffer(filename);
                function cont(buf) {
                    buf.cmd("goto_line", position);
                    buf.cmd("ensure_caret_visible");
                }
                ymacs.listenOnce("onBufferSwitch", cont);
                if (buf) {
                    ymacs.switchToBuffer(buf);
                } else {
                    this.cmd("find_file", filename);
                }
            };
            if (debug.length === 1) {
                goto(0);
            } else {
                this.cmd("popup_menu", {
                    items: debug.map(([sym, file, line]) => ({
                        label: Ymacs.raw(`<b>${sym.name ?? sym}</b> (${file}:${line})`)
                    })),
                    onSelect: goto,
                });
            }
        } else {
            throw new Ymacs_Exception("No symbol at point");
        }
    }),
    sl_xref_back_history: Ymacs_Interactive(function(){
        var history = this.getq("sl_xref_history");
        var pos = history.pop();
        if (!pos) {
            this.signalError(`No more history`, 2000);
            return;
        }
        var ymacs = this.ymacs;
        var buf = ymacs.getBuffer(pos.buffer);
        if (buf) {
            if (buf !== this) ymacs.switchToBuffer(buf);
            if (+buf.point() != +pos.point) buf.cmd("goto_char", pos.point);
        } else {
            this.signalError(`Buffer ${pos.buffer} has been deleted`);
        }
    }),
    sl_clear_output: Ymacs_Interactive(function(){
        var buf = get_repl_buffer();
        buf.setCode("");
        buf.cmd("sl_repl_prompt");
    }),
    sl_macroexpand_1: Ymacs_Interactive("P\nd", function(compmacs, point){
        macroexpand.call(this, "MACROEXPAND-1", compmacs, point);
    }),
    sl_macroexpand_all: Ymacs_Interactive("P\nd", function(compmacs, point){
        macroexpand.call(this, "MACROEXPAND-ALL", compmacs, point);
    }),
    sl_eval_buffer: Ymacs_Interactive(function(){
        compile_lisp(this, this.getCode());
    }),
    sl_eval_sexp: Ymacs_Interactive(function(){
        var points = find_toplevel_sexp(this, true);
        var expr = this.cmd("buffer_substring", points[0], points[1]);
        setTimeout(() => {
            eval_lisp(this, expr, find_package(this, points[0]));
        }, 1);
    }),
    sl_indent_sexp: Ymacs_Interactive(function(){
        var points = find_toplevel_sexp(this, false, true);
        if (points) {
            this.cmd("indent_region", points[0], points[1]);
        }
    }),
    sl_eval_region: Ymacs_Interactive("r", function(begin, end){
        eval_lisp(this, this.cmd("buffer_substring", begin, end), find_package(this, begin));
    }),
    sl_repl_prompt: function(){
        if (this._positionToRowCol(this.point()).col > 0)
            this.cmd("newline");
        var m = this.getq("sl_repl_marker");
        if (m) m.destroy();
        var pak = MACHINE().eval_string(false, "%::*PACKAGE*");
        var name = pak.name;
        this._disableUndo(() => {
            this.cmd("insert", name + "> ");
            this.cmd("end_of_line");
        });
        m = this.createMarker(null, true, "sl_repl");
        this.setq("sl_repl_marker", m);
        this.forAllFrames(function(frame){ // this stinks. :-\
            frame.ensureCaretVisible();
            frame.redrawModelineWithTimer();
            frame.redrawCaret(true);
        });
        this.resetUndoQueue();
        this.tokenizer.start();
    },
    sl_lisp_make_quick_parser: function() {
        let point = this.point();
        let mrepl = this.getq("sl_repl_marker");
        if (point >= mrepl) {
            return this.cmd("lisp_make_quick_parser", mrepl);
        } else {
            return this.cmd("lisp_make_quick_parser");
        }
    },
    sl_repl_eval: Ymacs_Interactive(function() {
        var self = this;
        var repl_start = self.getq("sl_repl_marker").getPosition();
        var code = self.cmd("buffer_substring", repl_start);
        if (!/\S/.test(code)) {
            self.signalInfo("No input", false, 2000);
            return true;
        }
        var pak1 = MACHINE().eval_string(false, "%::*PACKAGE*");
        self.ymacs.run_lisp("REPL-READ", code, function(ret){
            self.deleteOverlay("match-paren");
            if (ret.length === 1) {
                // Successful read. Add to history.
                var h = self.getq("sl_repl_history");
                if (h[0] != code) {
                    h.unshift(code);
                    localStorage.setItem(HISTORY_KEY, JSON.stringify(h.slice(0, 5000)));
                }
                // We want to reset the prompt now,
                // before evaluating the expression.
                self.cmd("end_of_buffer");
                self.cmd("sl_repl_prompt");
                self.ymacs.run_lisp("EVAL-PRINT", ret[0], function (ret) {
                    if (typeof ret != "string") ret = MACHINE().dump(ret);
                    sl_log(ret);
                    var pak2 = MACHINE().eval_string(false, "%::*PACKAGE*");
                    if (pak1 !== pak2) {
                        let pos = +self.point();
                        if (pos == +self.getq("sl_repl_marker")) {
                            self.cmd("beginning_of_line");
                            self.setq("sl_repl_marker", null);
                            self.cmd("delete_region", self.point(), pos);
                            self.cmd("sl_repl_prompt");
                        } else {
                            self.cmd("sl_repl_prompt");
                            sl_log(";; package changed.");
                        }
                    }
                });
            } else if (ret.length === 2) {
                // EOF.
                self.cmd("newline_and_indent");
            } else {
                // reader error
                self.cmd("goto_char", repl_start);
                self.cmd("forward_char", ret[4] - 1);
                setTimeout(() => self.popupMessage({
                    type: "error",
                    atCaret: true,
                    text: ret[1],
                }), 1);
            }
        });
    }),
    sl_repl_history_back: Ymacs_Interactive(function(){
        var a = HISTORY_COMPLETIONS;
        if (!/^sl_repl_history/.test(this.previousCommand)) {
            a = HISTORY_COMPLETIONS = get_relevant_history(this);
        } else if (this.previousCommand === "sl_repl_history_forward") {
            a.push(a.shift());
        }
        if (a.length > 0) {
            var txt = a.shift();
            a.push(txt);
            set_repl_input(this, txt);
        }
    }),
    sl_repl_history_forward: Ymacs_Interactive(function(){
        var a = HISTORY_COMPLETIONS;
        if (!/^sl_repl_history/.test(this.previousCommand)) {
            a = HISTORY_COMPLETIONS = get_relevant_history(this);
        } else if (this.previousCommand === "sl_repl_history_back") {
            a.unshift(a.pop());
        }
        if (a.length > 0) {
            var txt = a.pop();
            a.unshift(txt);
            set_repl_input(this, txt);
        }
    }),
    sl_repl_kill_input: Ymacs_Interactive(function(){
        var m = this.getq("sl_repl_marker");
        this._deleteText(m, this.getCodeSize());
        this.cmd("goto_char", m);
    }),
    sl_complete_symbol: Ymacs_Interactive("d", function(point){
        var ctx;
        switch (this.previousCommand) {
          case "sl_complete_symbol":
          case "undo":
          case "sl_repl_complete_symbol":
          case "sl_complete_symbol_indent":
            ctx = this.getq("sl_complete_symbol_context");
        }
        if (!ctx) {
            var start = this.cmd("save_excursion", function(){
                if (!this.cmd("search_backward_regexp", /[^-a-z0-9_*&^%$@!=+\/.<>?:]/ig))
                    this.cmd("beginning_of_buffer");
                else
                    this.cmd("forward_char");
                return this.point();
            });
            var text = this.cmd("buffer_substring", start, point).trim();
            var list = this.cmd("sl_get_symbol_completions", text);
            ctx = {
                start: start,
                list: list
            };
            this.setq("sl_complete_symbol_context", ctx);
        }
        if (ctx.list.length > 0) {
            var sym = ctx.list.shift();
            ctx.list.push(sym);
            this._replaceText(ctx.start, point, sym.toLowerCase());
            return true;
        }
    }),
    sl_complete_symbol_indent: Ymacs_Interactive("d", function(point){
        this.cmd("indent_line");
        this.cmd("sl_complete_symbol", point);
    }),
    sl_repl_complete_symbol: Ymacs_Interactive("d", function(point){
        if (!this.cmd("sl_complete_symbol", point))
            this.cmd("indent_line");
    }),
    sl_get_symbol_completions: function(query) {
        let pak = find_package(this);
        let cmpl = MACHINE().eval_string(
            pak,
            "(sl:ignore-errors (ymacs::exec-list-symbol-completions " + JSON.stringify(query) + "))"
        );
        if (!LispCons.isList(cmpl)) {
            return [];          // XXX: why's that?
        }
        return LispCons.toArray(cmpl);
    },
    sl_compile_file: Ymacs_Interactive(function() {
        var self = this;
        var filename = self.name;
        if (self.dirty() || !filename) {
            return self.signalError("Buffer not saved");
        }
        self.ymacs.run_lisp("COMPILE-FILE", filename, function(fasl_content){
            var filename_fasl = filename.replace(/(\.lisp)?$/, ".fasl");
            self.ymacs.fs_setFileContents(filename_fasl, fasl_content, null, function(stamp){
                if (!stamp) {
                    self.signalError("Error saving " + filename_fasl);
                } else {
                    self.signalInfo(filename_fasl + " saved.", false, 1000);
                }
            });
        });
    }),
    sl_recompile_everything: Ymacs_Interactive(function(){
        window.location.replace((window.location+"").replace(/\?.*$/, "") + "?recompile");
    }),
    sl_lisp_notify_message: function(msg) {
        // msg should be string, but if not...
        if (typeof msg != "string")
            msg = MACHINE().dump(msg);
        var buf = get_repl_buffer();
        var m = buf.getq("sl_repl_marker");
        var pos = buf._positionToRowCol(m.getPosition());
        msg = msg.replace(/[\s\n\t]*$/, "\n");
        buf._disableUndo(() => {
            buf.cmd("save_excursion", function(){
                buf.cmd("goto_line", pos.row + 1);
                buf.cmd("beginning_of_line");
                buf.cmd("insert", msg);
            });
        });
        buf.tokenizer.start();
    },
    sl_repl_set_package: Ymacs_Interactive(function(){
        this.ymacs.run_lisp("LIST-PACKAGES", pak_names => {
            this.cmd("minibuffer_prompt", "Package: ");
            this.cmd("minibuffer_read_string", pak_names, (name) => {
                this.ymacs.run_lisp("SET-PACKAGE", name, () => {
                    this.cmd("sl_repl_prompt");
                });
            });
        });
    }),
    sl_focus_dialog: Ymacs_Interactive(function(){
        let dlg = this.ymacs.getElement().querySelector(".Ymacs_Dialog");
        if (dlg) {
            dlg.focus();
        }
    }),
    sl_handle_comma: Ymacs_Interactive(function(){
        let repl = this;
        let m = repl.getq("sl_repl_marker");
        if (m != repl.point()) {
            return "ymacs-decline-key";
        }
        let commands = {
            "In package": () => {
                repl.cmd("sl_repl_set_package");
            },
            "Defparameter": () => {
                repl.cmd("minibuffer_prompt", "Name (symbol): ");
                repl.cmd("minibuffer_read_string", null, (name) => {
                    repl.cmd("minibuffer_prompt", "Value: ");
                    let mb = repl.getMinibuffer();
                    mb.setMark();
                    mb.transientMarker = mb.createMarker(mb.point(), true);
                    mb.cmd("insert", "*");
                    mb.ensureTransientMark();
                    repl.cmd("minibuffer_read_string", null, (value) => {
                        set_repl_input(repl, `(defparameter ${name} ${value})`);
                        repl.cmd("sl_repl_eval");
                    }, (mb, value, cont) => {
                        value = value.trim();
                        repl.ymacs.run_lisp("READ", false, value, ([_, pos]) => {
                            if (pos < value.length) {
                                mb.signalError("Too many forms");
                                return;
                            }
                            cont(true);
                        });
                    });
                }, (mb, name, cont) => {
                    // validator for name
                    name = name.trim();
                    repl.ymacs.run_lisp("READ", false, name, ([data, pos]) => {
                        if (!(data instanceof LispSymbol)) {
                            mb.signalError("Not a symbol", false, 2000);
                            return;
                        }
                        if (pos < name.length) {
                            mb.signalError("Too many forms");
                            return;
                        }
                        cont(true);
                    });
                });
            },
            "Open file": () => {
                repl.ymacs.run_lisp("READ-EVAL", false, "%::*CORE-FILES*", (files) => {
                    files = LispCons.toArray(files);
                    repl.cmd("minibuffer_prompt", "Open file: ");
                    repl.cmd("minibuffer_read_string", files, file => {
                        repl.cmd("find_file", file);
                    });
                });
            },
            "Recompile all": () => {
                repl.cmd("sl_recompile_everything");
            },
            "Clear output": () => {
                repl.cmd("sl_clear_output");
            },
            "Color theme": () => {
                repl.cmd("set_color_theme");
            },
            "DEMO: clock": () => {
                set_repl_input(repl, `(sl:load "examples/clock.lisp")`);
                repl.cmd("sl_repl_eval");
            },
            "DEMO: chess viewer": () => {
                repl.ymacs.run_lisp("READ-EVAL", false, `(sl:unless (sl:ignore-errors (find-package :pgn-viewer))
                                                           (sl:load "examples/pgn-viewer.lisp"))`,
                                    () => {
                                        set_repl_input(repl, `(pgn-viewer::lichess "vlbz")`);
                                        repl.cmd("sl_repl_eval");
                                    });
            },
            "Load/run test suite": () => {
                repl.ymacs.run_lisp("READ-EVAL", false, `(sl:load "test/all.lisp")`, () => {
                    set_repl_input(repl, `(sl-test:run-tests :log nil)`);
                    repl.cmd("sl_repl_eval");
                });
            },
            "SLip on Github": () => {
                window.open("https://github.com/mishoo/slip/");
            },
        };
        repl.cmd("minibuffer_prompt", "Command: ");
        repl.cmd("minibuffer_read_string", Object.keys(commands), cmd => {
            let handler = commands[cmd];
            if (!handler) {
                repl.signalError("No command", false, 1000);
                return;
            }
            handler();
        });
    }),
    sl_history_search: Ymacs_Interactive(function(){
        let repl = this;
        let m = repl.getq("sl_repl_marker");
        if (m != repl.point()) {
            return "ymacs-decline-key";
        }
        repl.cmd("minibuffer_prompt", "Search history (regexp): ");
        repl.cmd("minibuffer_read_string", null, (query) => {
            let rx;
            try {
                rx = new RegExp(query, "i");
            } catch (ex) {
                repl.signalError("Invalid regexp", false, 2000);
                return;
            }
            let a = HISTORY_COMPLETIONS = get_relevant_history_rx(repl, rx);
            if (a.length > 0) {
                var txt = a.shift();
                a.push(txt);
                set_repl_input(repl, txt);
                repl.previousCommand = "sl_repl_history_back";
                repl.forAllFrames(function (frame) { // this stinks again. :-\
                    frame.ensureCaretVisible();
                    frame.redrawModelineWithTimer();
                    frame.redrawCaret(true);
                });
                repl.tokenizer.start();
            }
        });
    }),
    sl_show_history: Ymacs_Interactive(function(){
        let buf = popup_buffer("*sl-repl-history*");
        let history = JSON.parse(localStorage.getItem(HISTORY_KEY) || "[]");
        buf.setCode(history.join("\n\n"));
    }),
});

var HISTORY_COMPLETIONS;

function uniq(a) {
    if (a.length <= 1) return a;
    for (var ret = [ a[0] ], i = 1; i < a.length; ++i) {
        var el = a[i];
        if (el != ret.at(-1)) ret.push(el);
    }
    return ret;
};

function get_relevant_history(buf) {
    var h = buf.getq("sl_repl_history").slice();
    var m = buf.getq("sl_repl_marker");
    var input = buf.cmd("buffer_substring", m, buf.point());
    if (input) {
        h = h.filter(function(el){
            return el.toLowerCase().indexOf(input) >= 0;
        });
        h = uniq(h);
    }
    return h;
};

function get_relevant_history_rx(buf, rx) {
    var h = buf.getq("sl_repl_history").slice();
    h = h.filter(function(el){
        return rx.test(el);
    });
    h = uniq(h);
    return h;
};

function get_repl_input(buf) {
    var m = buf.getq("sl_repl_marker");
    return buf.cmd("buffer_substring", m).trim();
};

function set_repl_input(buf, text) {
    var m = buf.getq("sl_repl_marker");
    buf._replaceText(m, buf.getCodeSize(), text);
    buf.deleteOverlay("match-paren");
};

function eval_lisp(buf, expr, pack = false) {
    var start = new Date().getTime();
    get_repl_buffer().deleteOverlay("match-paren");
    buf.ymacs.run_lisp("EVAL-STRING", pack, expr, true, function(val){
        var end = new Date().getTime();
        if (typeof val != "string") val = MACHINE().dump(val);
        sl_log(val + "\n;; <== in " + ((end - start) / 1000).toFixed(3) + "s");
    });
};

function compile_lisp(buf, code) {
    var start = new Date().getTime();
    get_repl_buffer().deleteOverlay("match-paren");
    buf.ymacs.run_lisp("COMPILE-STRING", code, buf.name, function(val){
        var end = new Date().getTime();
        // sl_log(val);
        window.last_fasl = val;
        sl_log(`;; ${buf.name} compiled in ` + ((end - start) / 1000).toFixed(3) + "s");
    });
};

Ymacs_Keymap.get("emacs").defineKeys({
    "C-c s r": Ymacs_Interactive(function(){
        this.cmd("switch_to_buffer", get_repl_buffer());
    }),
    "C-c s s": Ymacs_Interactive(function(){
        this.cmd("switch_to_buffer", "*sl-output*");
    })
});

let Ymacs_Keymap_SL_REPL = Ymacs_Keymap.define("slip_repl", {
    "Enter" : "sl_repl_eval_or_copy_sexp",
    "C-Enter" : "newline_and_indent",
    "C-c Enter" : "sl_macroexpand_1",
    "M-p && C-ArrowUp" : "sl_repl_history_back",
    "M-n && C-ArrowDown" : "sl_repl_history_forward",
    "M-C-Delete" : "sl_repl_kill_input",
    "Tab" : "sl_repl_complete_symbol",
    "C-c M-p": "sl_repl_set_package",
    "Home && C-a" : "sl_repl_beginning_of_input",
    ",": "sl_handle_comma",
    "M-r": "sl_history_search",
});

Ymacs_Buffer.setGlobal("sl_xref_history", []);

Ymacs_Buffer.newMode("sl_mode", function(){
    this.cmd("lisp_mode", true);
    this.setTokenizer(new Ymacs_Tokenizer({ type: "sl_lisp", buffer: this }));
    this.pushKeymap(Ymacs_Keymap_SL);
    var save_modeline = this.getq("modeline_custom_handler");
    this.setq("modeline_custom_handler", function(){
        this.preventUpdates();
        var ret = [ "SL" ];
        var pak = find_in_package(this, this.point());
        if (pak) {
            pak = pak.replace(/^\(in-package\s*/, "(%::find-package '"); // that's a pervert hack
            pak = `(sl:ignore-errors ${pak})`;
            try {
                pak = MACHINE().eval_string(false, pak);
            } catch(ex) {
                pak = false;
            }
        } else {
            pak = this.getq("sl_package") || MACHINE().eval_string(false, "%::*PACKAGE*");
        }
        if (pak && typeof pak != "string") {
            pak = pak.name;
        }
        if (!pak) {
            pak = "<span style='color:red'>(package not defined)</span>";
        }
        ret.push(pak);
        this.resumeUpdates();
        return ret.join(" ");
    });
    return function() {
        this.popKeymap(Ymacs_Keymap_SL);
        this.cmd("lisp_mode", false);
        this.setq("modeline_custom_handler", save_modeline);
    };
});

Ymacs_Buffer.newMode("sl_repl_mode", function(){
    this._boundPosition = (pos, side) => {
        if (side != null) {
            let m = this.getq("sl_repl_marker");
            if (m) {
                let end = m.getPosition();
                let rc = this._positionToRowCol(end);
                let start = this._rowColToPosition(rc.row, 0);
                if (start <= pos && pos < end)
                    return null;
            }
        }
        return Ymacs_Buffer.prototype._boundPosition.call(this, pos);
    };
    this.cmd("sl_mode");
    this.cmd("sl_repl_prompt");
    this.setTokenizer(new Ymacs_Tokenizer({ type: "sl_lisp_repl", buffer: this }));
    this.pushKeymap(Ymacs_Keymap_SL_REPL);
    this.setq("modeline_custom_handler", null);
    var history = localStorage.getItem(HISTORY_KEY) || "[]";
    this.setq("sl_repl_history", JSON.parse(history));
    return function() {
        this.popKeymap(Ymacs_Keymap_SL_REPL);
        this._boundPosition = Ymacs_Buffer.prototype._boundPosition;
        this.cmd("sl_mode", false);
    };
});

var THE_EDITOR;

function list_local_fasls() {
    let store = THE_EDITOR.ls_get();
    let fasls = [];
    (function dive(prefix, store){
        if (store) for (let [ key, val ] of Object.entries(store)) {
            if (typeof val === "object") {
                dive(prefix + key + "/", val);
            } else if (/\.fasl$/.test(key)) {
                fasls.push(prefix + key);
            }
        }
    })("", store);
    return fasls;
}

let Ymacs_Keymap_Mexp = Ymacs_Keymap.define(null, {
    "q" : "delete_frame",
});

function popup_buffer(name) {
    let ed = THE_EDITOR;
    let buf = ed.getBuffer(name);
    if (!buf) {
        buf = ed.createBuffer({ name: name });
        buf.dirty = () => false;
        buf.cmd("sl_mode");
    }
    let current = ed.getActiveFrame();
    let frame = ed.getBufferFrames(buf)[0];
    if (!frame) {
        frame = current.split();
        frame.setBuffer(buf);
        ed.setActiveFrame(frame);
        current.recenterTopBottom(0);
    }
    return buf;
}

function get_macroexpand_buffer(pak) {
    let buf = popup_buffer("*macroexpand*");
    buf.setq("sl_package", pak);
    buf.pushKeymap(Ymacs_Keymap_Mexp);
    return buf;
}

function get_repl_buffer() {
    var ed = THE_EDITOR;
    var repl = ed.getBuffer("*sl-repl*");
    if (!repl) {
        var frame = ed.getActiveFrame(), buf = ed.getActiveBuffer();
        repl = ed.createBuffer({ name: "*sl-repl*" });
        repl.dirty = () => false;
        repl.setCode(`\
;; SLip build ${window.SLIP_COMMIT ?? '(unavailable)'} ${window.SLIP_DATE ?? ''}
;; Hacks and glory await!
;; NEW: type comma at prompt for a quick menu.
\n`);
        repl.cmd("end_of_buffer");

        let fasls = list_local_fasls();
        if (fasls.length > 0 && window.SLIP_COMMIT && window.SLIP_COMMIT != localStorage.getItem(".slip_commit")) {
            repl.cmd("insert", `\
;; There are FASL files in your local storage, but the server
;; build tag changed since the last time you saved them.
;;
${fasls.map(f => `;;     - ${f}\n`).join("")}\
;;
;; They have been ignored at load time.
;; I recommend you to run (%:%ls-purge-fasls) to discard them.
\n`);
        }

        repl.cmd("sl_repl_mode");
        buf.cmd("switch_to_buffer", "*sl-repl*");
        ed.setActiveFrame(frame);
    }
    return repl;
};

export function make_desktop(load_files = []) {
    window.addEventListener("beforeunload", ev => {
        ev.preventDefault();
    });
    var ymacs = THE_EDITOR = window.YMACS = new Ymacs_SL({ ls_keyName: ".slip" });
    let savedTheme = localStorage.getItem(".slip-theme");
    if (savedTheme && ymacs.setColorTheme(JSON.parse(savedTheme), true)) {
        // we cool.
    } else if (window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches) {
        ymacs.setColorTheme([ "ef-elea-dark" ], true);
    } else {
        ymacs.setColorTheme([ "ef-elea-light" ], true);
    }
    let barCursor = localStorage.getItem(".slip-bar-cursor");
    if (barCursor === "true") {
        ymacs.toggleBarCursor(true);
    }
    ymacs.addClass("Ymacs-hl-line");
    document.body.appendChild(ymacs.getElement());

    // hook on *standard-output*, *error-output* and *trace-output*
    [ "*STANDARD-OUTPUT*",
      "*ERROR-OUTPUT*",
      "*TRACE-OUTPUT*"
    ].forEach(function(sym){
        var stream = MACHINE().eval_string("SL", sym);
        var buffer_for_repl = "";
        stream.onData = function(stream, str) {
            var ed = THE_EDITOR;
            var out = ed.getBuffer("*sl-output*");
            if (!out) {
                out = ed.createBuffer({ name: "*sl-output*" });
            }
            out._disableUndo(() => {
                out.preventUpdates();
                out.cmd("end_of_buffer");
                out.cmd("insert", str);
                out.forAllFrames(function(frame){
                    frame.ensureCaretVisible();
                    frame.redrawModelineWithTimer();
                });
                out.resumeUpdates();
            });
            var m = /^(.*)\n(.*)$/s.exec(str);
            if (m) {
                sl_log(buffer_for_repl + m[1]);
                buffer_for_repl = m[2];
            } else {
                buffer_for_repl += str;
            }
        };
    });

    return () => {
        setTimeout(() => {
            ymacs.focus();
            let buf = get_repl_buffer();
            if (load_files.length === 0) {
                load_files = ["ide/info.md"];
            }
            load_files.forEach(name => {
                buf.cmd("split_frame_horizontally");
                buf.cmd("other_frame");
                ymacs.listenOnce("onBufferSwitch", (buf) => buf.cmd("other_frame"));
                buf.cmd("find_file", name);
            });
        }, 10);
    };
};
