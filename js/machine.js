import { LispCons } from "./list.js";
import {
    LispSymbol, LispPackage, LispHash, LispHashEqual, LispChar, LispClosure,
    LispArray, LispStruct, LispStdInstance, LispMutex, LispProcess
} from "./types.js";
import { LispPrimitiveError } from "./error.js";
import { repeat_string, pad_string } from "./utils.js";
import { LispStack, Values } from "./stack.js";

let BASE_PACK = LispPackage.get("%");
let KEYWORD_PACK = LispPackage.get("KEYWORD");
let S_QUOTE = LispSymbol.get("QUOTE");
let S_NIL = LispSymbol.get("NIL");
let S_T = LispSymbol.get("T");
let S_ALLOW_OTHER_KEYS = KEYWORD_PACK.intern("ALLOW-OTHER-KEYS");

export const STATUS_FINISHED = 0;
export const STATUS_RUNNING = 1;
export const STATUS_WAITING = 2;
export const STATUS_LOCKED = 3;
export const STATUS_HALTED = 4;

export const OP = {
    NOP: 0,
    LVAR: 1,
    LSET: 2,
    GVAR: 3,
    GSET: 4,
    BIND: 5,
    FGVAR: 6,
    FGSET: 7,
    POP: 8,
    CONST: 9,
    JUMP: 10,
    TJUMP: 11,
    FJUMP: 12,
    BLOCK: 13,
    LJUMP: 14,
    LRET: 15,
    NOT: 16,
    SETCC: 17,
    SAVE: 18,
    RET: 19,
    CALL: 20,
    UPOPEN: 21,
    UPEXIT: 22,
    UPCLOSE: 23,
    CATCH: 24,
    THROW: 25,
    LET: 26,
    ARGS: 27,
    ARG_: 28,
    FRAME: 29,
    VAR: 30,
    VARS: 31,
    UNFR: 32,
    FN: 33,
    PRIM: 34,
    NIL: 35,
    T: 36,
    CONS: 37,
    LIST: 38,
    LIST_: 39,
    CC: 40,
    CAR: 41,
    CDR: 42,
    CAAR: 43,
    CADR: 44,
    CDAR: 45,
    CDDR: 46,
    CAAAR: 47,
    CAADR: 48,
    CADAR: 49,
    CADDR: 50,
    CDAAR: 51,
    CDADR: 52,
    CDDAR: 53,
    CDDDR: 54,
    CAAAAR: 55,
    CAAADR: 56,
    CAADAR: 57,
    CAADDR: 58,
    CADAAR: 59,
    CADADR: 60,
    CADDAR: 61,
    CADDDR: 62,
    CDAAAR: 63,
    CDAADR: 64,
    CDADAR: 65,
    CDADDR: 66,
    CDDAAR: 67,
    CDDADR: 68,
    CDDDAR: 69,
    CDDDDR: 70,
    PROGV: 71,
    NULLS: 72,
    LSETPS: 73,
    XARGS: 74,
    LPOP: 75,
    EQ: 76,
    GLPOP: 77,
    TJUMPK: 78,
    FJUMPK: 79,
    VALUES: 80,
    MVB: 81,
    SELF: 82,
    ADD: 83,
    SUB: 84,
    INC: 85,
    DEC: 86,
    LT: 87,
    LTE: 88,
    GT: 89,
    GTE: 90,
    NUMEQ: 91,
    NUMNEQ: 92,
    PLUSP: 93,
    MINUSP: 94,
    APPLY: 95,
    NARGS: 96,
    BAND: 97,
    BIOR: 98,
    BXOR: 99,
    BASH: 100,
    BCNT: 101,
    BNOT: 102,
    LDB: 103,
    DPB: 104,
    CASE: 105,
    LIST1: 106,
};

const OP_LEN = [
    0 /* NOP */,
    2 /* LVAR */,
    2 /* LSET */,
    1 /* GVAR */,
    1 /* GSET */,
    2 /* BIND */,
    1 /* FGVAR */,
    1 /* FGSET */,
    0 /* POP */,
    1 /* CONST */,
    1 /* JUMP */,
    1 /* TJUMP */,
    1 /* FJUMP */,
    0 /* BLOCK */,
    2 /* LJUMP */,
    2 /* LRET */,
    0 /* NOT */,
    0 /* SETCC */,
    1 /* SAVE */,
    0 /* RET */,
    1 /* CALL */,
    1 /* UPOPEN */,
    0 /* UPEXIT */,
    0 /* UPCLOSE */,
    1 /* CATCH */,
    0 /* THROW */,
    1 /* LET */,
    1 /* ARGS */,
    1 /* ARG_ */,
    0 /* FRAME */,
    0 /* VAR */,
    1 /* VARS */,
    2 /* UNFR */,
    2 /* FN */,
    2 /* PRIM */,
    0 /* NIL */,
    0 /* T */,
    0 /* CONS */,
    1 /* LIST */,
    1 /* LIST_ */,
    0 /* CC */,
    0 /* CAR */,
    0 /* CDR */,
    0 /* CAAR */,
    0 /* CADR */,
    0 /* CDAR */,
    0 /* CDDR */,
    0 /* CAAAR */,
    0 /* CAADR */,
    0 /* CADAR */,
    0 /* CADDR */,
    0 /* CDAAR */,
    0 /* CDADR */,
    0 /* CDDAR */,
    0 /* CDDDR */,
    0 /* CAAAAR */,
    0 /* CAAADR */,
    0 /* CAADAR */,
    0 /* CAADDR */,
    0 /* CADAAR */,
    0 /* CADADR */,
    0 /* CADDAR */,
    0 /* CADDDR */,
    0 /* CDAAAR */,
    0 /* CDAADR */,
    0 /* CDADAR */,
    0 /* CDADDR */,
    0 /* CDDAAR */,
    0 /* CDDADR */,
    0 /* CDDDAR */,
    0 /* CDDDDR */,
    0 /* PROGV */,
    1 /* NULLS */,
    2 /* LSETPS */,
    5 /* XARGS */,
    2 /* LPOP */,
    0 /* EQ */,
    1 /* GLPOP */,
    1 /* TJUMPK */,
    1 /* FJUMPK */,
    1 /* VALUES */,
    1 /* MVB */,
    1 /* SELF */,
    0 /* ADD */,
    0 /* SUB */,
    0 /* INC */,
    0 /* DEC */,
    0 /* LT */,
    0 /* LTE */,
    0 /* GT */,
    0 /* GTE */,
    0 /* NUMEQ */,
    0 /* NUMNEQ */,
    0 /* PLUSP */,
    0 /* MINUSP */,
    1 /* APPLY */,
    1 /* NARGS */,
    0 /* BAND */,
    0 /* BIOR */,
    0 /* BXOR */,
    0 /* BASH */,
    0 /* BCNT */,
    0 /* BNOT */,
    2 /* LDB */,
    2 /* DPB */,
    2 /* CASE */,
    0 /* LIST1 */,
];

const OP_REV = Object.keys(OP);

export function want_bound(name, val) {
    if (val === undefined) error(`Symbol ${dump(name)} not bound`);
    return val;
}

// normal RET context
export class LispRet {
    constructor(m, pc) {
        this.f = m.f;
        this.code = m.code;
        this.pc = pc;
        this.env = m.env;
        this.denv = m.denv;
    }
    run(m, retval) {
        m.f = this.f;
        m.code = this.code;
        m.pc = this.pc;
        m.env = this.env;
        m.denv = this.denv;
        m.push(retval);
    }
}

export class LispRetNoVal extends LispRet {
    run(m) {
        m.f = this.f;
        m.code = this.code;
        m.pc = this.pc;
        m.env = this.env;
        m.denv = this.denv;
    }
}

class LispCleanup {
    constructor(m, addr) {
        this.ret = new LispLongRet(m);
        this.addr = addr;
    }
    run(m) {
        this.ret.unwind(m, this.addr);
    }
}

// return context for TAGBODY and BLOCK
class LispLongRet {
    constructor(m) {
        this.f = m.f;
        this.code = m.code;
        this.env = m.env;
        this.denv = m.denv;
        this.slen = m.stack.sp;
    }
    unwind(m, addr) {
        m.f = this.f;
        m.code = this.code;
        m.env = this.env;
        m.denv = this.denv;
        m.stack.sp = this.slen;
        m.pc = addr;
    }
    run(m, addr, retval) {
        // figure out if we need to execute cleanup hooks
        while (m.denv && m.denv !== this.denv) {
            let c = m.denv.car;
            m.denv = m.denv.cdr;
            if (c instanceof LispCleanup) {
                c.run(m);
                m.push(this.run.bind(this, m, addr, retval));
                return;
            }
        }
        this.unwind(m, addr);
        if (retval !== undefined) m.push(retval);
    }
}

// continuations
class LispCC {
    constructor(m) {
        this.stack = m.stack.copy();
        this.denv = m.denv;
    }
    run(m) {
        m.stack.restore(this.stack);
        m.denv = this.denv;
    }
}

// dynamic bindings
class LispBinding {
    constructor(symbol, value) {
        this.symbol = symbol;
        this.value = value;
    }
}

class LispCatch {
    constructor(m, addr, tag) {
        this.ret = new LispLongRet(m);
        this.addr = addr;
        this.tag = tag;
    }
    run(m, retval) {
        this.ret.run(m, this.addr, retval);
    }
}

const SINGLE_VALUE_OPS = [
    "LVAR", "LSET", "GVAR", "GSET", "FGVAR", "FGSET", "CONST",
    "NOT", "FN", "NIL", "T", "CONS", "LIST", "LIST_", "LIST1", "LPOP",
    "EQ", "GLPOP", "ADD", "SUB", "INC", "DEC", "LT", "LTE", "GT", "GTE",
    "NUMEQ", "NUMNEQ", "PLUSP", "MINUSP",
    "BAND", "BIOR", "BXOR", "BASH", "BCNT", "BNOT", "LDB", "DPB",
];

var optimize = (function(){
    function find_target(code, label) {
        let idx = code.indexOf(label);
        if (idx >= 0) {
            while (++idx < code.length) {
                if (!(code[idx] instanceof LispSymbol)) {
                    return idx;
                }
            }
        }
        return 0;
    }
    function next_instr(code, i, len) {
        let a = [];
        while (i < code.length && len > 0) {
            if (!(code[i] instanceof LispSymbol)) {
                a.push(code[i]);
                --len;
            }
            ++i;
        }
        return a;
    }
    function used_label(code, label) {
        for (var i = 0; i < code.length; i++) {
            var instr = code[i];
            if (instr[0] === "FN" && used_label(instr[1], label))
                return true;
            if (op_has_label(instr[0])) {
                if (instr[1] === label) return true;
                if (Array.isArray(instr[1]) && instr[1].includes(label)) return true;
            }
        }
    }
    function optimize1(code, i, pass) {
        var el = code[i];
        if (el instanceof LispSymbol) {
            if (!used_label(code, el)) {
                code.splice(i, 1);
                return true;
            }
            return false;
        }
        if (i < code.length && code[i][0] == "TJUMPK") {
            let tgt = find_target(code, code[i][1]);
            if (tgt && code[tgt][0] == "FJUMP") {
                let nt = new LispSymbol();
                code[i] = [ "TJUMP", nt ];
                code.splice(tgt+1, 0, nt);
                return true;
            }
            if (tgt && code[tgt][0] == "TJUMP") {
                code[i] = code[tgt];
                return true;
            }
        }
        if (i+2 < code.length && (code[i][0] == "TJUMPK" || code[i][0] == "FJUMPK")
            && code[i+1][0] == "NIL"
            && code[i+2] === code[i][1])
        {
            // [[TF]JUMPK L1] [NIL] L1 -> (nothing)
            code.splice(i, 2, [ "VALUES", 1 ]); // must keep only one value, as would TJUMPK.
            return true;
        }
        if (i+2 < code.length && code[i][0] == "TJUMP" && code[i+1][0] == "JUMP" && code[i+2] === code[i][1]) {
            // [TJUMP L1] [JUMP L2] L1 -> [FJUMP L2] L1
            code.splice(i, 2, [ "FJUMP", code[i+1][1] ]);
            return true;
        }
        if (i+2 < code.length && code[i][0] == "TJUMPK" && code[i+1][0] == "JUMP" && code[i+2] === code[i][1]) {
            // [TJUMPK L1] [JUMP L2] L1 -> [FJUMPK L2] L1
            code.splice(i, 2, [ "FJUMPK", code[i+1][1] ]);
            return true;
        }
        if (i+2 < code.length && code[i][0] == "FJUMP" && code[i+1][0] == "JUMP" && code[i+2] === code[i][1]) {
            // [FJUMP L1] [JUMP L2] L1 -> [TJUMP L2] L1
            code.splice(i, 2, [ "TJUMP", code[i+1][1] ]);
            return true;
        }
        if (i+2 < code.length && code[i][0] == "FJUMPK" && code[i+1][0] == "JUMP" && code[i+2] === code[i][1]) {
            // [FJUMPK L1] [JUMP L2] L1 -> [TJUMPK L2] L1
            code.splice(i, 2, [ "TJUMPK", code[i+1][1] ]);
            return true;
        }
        if (i+1 < code.length && code[i][0] == "NIL" && code[i+1][0] == "JUMP") {
            // [NIL] [JUMP L1] ... L1 [FJUMP L2] -> [JUMP L2]
            let tgt = find_target(code, code[i+1][1]);
            if (tgt && code[tgt][0] == "FJUMP") {
                code.splice(i, 1, [ "JUMP", code[tgt][1] ]);
                return true;
            }
        }
        if (code[i][0] == "FJUMP") {
            // [FJUMP L1] ... L1 [NIL] [FJUMP L2] -> [FJUMP L2]
            let tgt = find_target(code, code[i][1]);
            if (tgt) {
                let a = next_instr(code, tgt, 2); // discard in-between labels
                if (a.length == 2 && a[0][0] == "NIL" && a[1][0] == "FJUMP") {
                    code[i][1] = a[1][1];
                    return true;
                }
            }
        }
        if (i+1 < code.length && code[i][0] == "NUMNEQ" && code[i+1][0] == "NOT") {
            code.splice(i, 2, [ "NUMEQ" ]);
            return true;
        }
        if (i+1 < code.length && code[i][0] == "NUMEQ" && code[i+1][0] == "NOT") {
            code.splice(i, 2, [ "NUMNEQ" ]);
            return true;
        }
        if (i+1 < code.length && ["LVAR", "LSET"].includes(code[i][0])
            && code[i+1][0] === "LSET"
            && code[i+1][1] === code[i][1]
            && code[i+1][2] === code[i][2])
        {
            code.splice(i+1, 1);
        }
        if (/^(?:JUMP|LJUMP|RET|LRET|CALL|APPLY|SELF)$/.test(el[0])) {
            for (var j = i + 1; j < code.length; ++j) {
                if (code[j] instanceof LispSymbol) break;
            }
            let len = j - i - 1;
            if (len > 0) {
                code.splice(i + 1, len);
                return true;
            }
        }
        if (i + 3 < code.length
            && code[i][0] == "CONST"
            && typeof code[i][1] == "number"
            && code[i][1] < 0
            && code[i+1][0] == "BASH"
            && code[i+2][0] == "CONST"
            && code[i+3][0] == "BAND")
        {
            code.splice(i, 4, [ "LDB", -code[i][1], code[i+2][1] ]);
            return true;
        }
        switch (el[0]) {
          case "VARS":
            if (el[1] == 1) {
                code.splice(i, 1, [ "VAR" ]);
                return true;
            }
            break;
          case "JUMP":
          case "TJUMP":
          case "FJUMP":
            for (var j = i + 1; j < code.length && code[j] instanceof LispSymbol; ++j) {
                if (el[1] === code[j]) {
                    if (el[0] == "JUMP") code.splice(i, 1);
                    else code.splice(i, 1, [ "POP" ]);
                    return true;
                }
            }
            break;
          case "LVAR":
            if (i+1 < code.length && code[i+1][0] == "POP") {
                code.splice(i, 2);
                return true;
            }
            if (i+8 < code.length &&
                code[i+1][0] == "LET" && code[i+1][1] == 1 &&
                code[i+2][0] == "LVAR" && code[i+2][1] == 0 && code[i+2][2] == 0 &&
                code[i+3][0] == "CDR" &&
                code[i+4][0] == "LSET" && code[i+4][1] == el[1] + 1 && code[i+4][2] == el[2] &&
                code[i+5][0] == "POP" &&
                code[i+6][0] == "LVAR" && code[i+6][1] == 0 && code[i+6][2] == 0 &&
                code[i+7][0] == "CAR" &&
                code[i+8][0] == "UNFR" && code[i+8][1] == 1 && code[i+8][2] == 0)
            {
                el[0] = "LPOP";
                code.splice(i + 1, 8);
                return true;
            }
            break;
          case "GVAR":
            if (i+1 < code.length && code[i+1][0] == "POP") {
                code.splice(i, 2);
                return true;
            }
            if (i+8 < code.length &&
                code[i+1][0] == "LET" && code[i+1][1] == 1 &&
                code[i+2][0] == "LVAR" && code[i+2][1] == 0 && code[i+2][2] == 0 &&
                code[i+3][0] == "CDR" &&
                code[i+4][0] == "GSET" && code[i+4][1] == el[1] &&
                code[i+5][0] == "POP" &&
                code[i+6][0] == "LVAR" && code[i+6][1] == 0 && code[i+6][2] == 0 &&
                code[i+7][0] == "CAR" &&
                code[i+8][0] == "UNFR" && code[i+8][1] == 1 && code[i+8][2] == 0)
            {
                el[0] = "GLPOP";
                code.splice(i + 1, 8);
                return true;
            }
            break;
          case "PRIM":
            if (el[1].pak === BASE_PACK && el[2] >= 0) {
                if (/^C[AD]{1,4}R$/.test(el[1].name) && el[2] == 1) {
                    code.splice(i, 1, [ el[1].name ]);
                    return true;
                }
                switch (el[1].name) {
                  case "CONS":
                    if (el[2] == 2) {
                        code.splice(i, 1, [ "CONS" ]);
                        return true;
                    }
                    break;
                  case "LIST":
                    code.splice(i, 1, [ "LIST", el[2] ]);
                    return true;
                  case "LIST*":
                    code.splice(i, 1, [ "LIST_", el[2] ]);
                    return true;
                  case "EQ":
                  case "EQL":
                    if (el[2] == 2) {
                        code.splice(i, 1, [ "EQ" ]);
                        return true;
                    }
                    break;
                  case "NULL":
                  case "NOT":
                    if (el[2] == 1) {
                        code.splice(i, 1, [ "NOT" ]);
                        return true;
                    }
                    break;
                }
            }
            break;
        }
        switch (el[0]) {
          case "GSET":
          case "GVAR":
            if (i+2 < code.length &&
                code[i+1][0] == "POP" &&
                code[i+2][0] == "GVAR" &&
                code[i+2][1] == el[1]) {
                code.splice(i + 1, 2);
                return true;
            }
            if (pass > 0 &&
                i+2 < code.length &&
                code[i+1][0] == "FJUMP" &&
                code[i+2][0] == "GVAR" &&
                code[i+2][1] == el[1])
            {
                code[i+1][0] = "FJUMPK";
                code.splice(i + 2, 1);
                return true;
            }
            break;
          case "LSET":
          case "LVAR":
            if (i+2 < code.length &&
                code[i+1][0] == "POP" &&
                code[i+2][0] == "LVAR" &&
                code[i+2][1] == el[1] &&
                code[i+2][2] == el[2]) {
                code.splice(i + 1, 2);
                return true;
            }
            if (pass > 0 &&
                i+2 < code.length &&
                code[i+1][0] == "FJUMP" &&
                code[i+2][0] == "LVAR" &&
                code[i+2][1] == el[1] &&
                code[i+2][2] == el[2])
            {
                code[i+1][0] = "FJUMPK";
                code.splice(i + 2, 1);
                return true;
            }
            break;
          case "SAVE":
          case "FJUMP":
          case "TJUMP":
          case "FJUMPK":
          case "TJUMPK":
            // SAVE L1; ... L1: JUMP L2 --> SAVE L2
            var idx = find_target(code, el[1]);
            if (idx && code[idx][0] == "JUMP") {
                el[1] = code[idx][1];
                return true;
            }
            break;
          case "JUMP":
            var idx = find_target(code, el[1]);
            if (idx && /^(?:JUMP|RET)$/.test(code[idx][0])) {
                code[i] = code[idx];
                return true;
            }
            break;
          case "RET":
            if (i+2 < code.length && code[i+1] instanceof LispSymbol && code[i+2][0] == "RET") {
                // RET; L1; RET --> L1; RET
                code.splice(i, 3, code[i+1], el);
                return true;
            }
            break;
          case "UNFR":
            if (i+1 < code.length) {
                if (code[i+1][0] == "UNFR") {
                    code[i][1] += code[i+1][1];
                    code[i][2] += code[i+1][2];
                    code.splice(i + 1, 1);
                    return true;
                }
                if ([ "RET" ].includes(code[i+1][0])) {
                    code.splice(i, 1);
                    return true;
                }
                if (el[2] === 0 && [ "LRET", "LJUMP" ].includes(code[i+1][0])) {
                    code[i+1][2] += el[1];
                    code.splice(i, 1);
                    return true;
                }
                if ([ "NIL", "T", "CONST", "VALUES", "PRIM", "POP", "CALL", "SELF", "APPLY",
                      "CONS", "LIST", "LIST1", "LIST_", "NOT" ].includes(code[i+1][0])
                    || /^(?:C[AD]+R)$/.test(code[i+1][0]))
                {
                    [ code[i], code[i+1] ] = [ code[i+1], code[i] ];
                    return true;
                }
                if (el[2] === 0 && [ "GVAR" ].includes(code[i+1][0])) {
                    [ code[i], code[i+1] ] = [ code[i+1], code[i] ];
                    return true;
                }
                // if ([ "LVAR" ].includes(code[i+1][0])) {
                //     code[i+1][1] += el[1];
                //     [ code[i], code[i+1] ] = [ code[i+1], code[i] ];
                //     return true;
                // }
            }
            break;
        }
        if (i+1 < code.length) {
            if ((el[0] == "CONST" && el[1] === false) || el[0] == "NIL") {
                switch (code[i+1][0]) {
                  case "FJUMP":
                  case "FJUMPK":
                    code.splice(i, 2, [ "JUMP", code[i+1][1] ]);
                    return true;
                  case "TJUMP":
                  case "TJUMPK":
                    code.splice(i, 2);
                    return true;
                  case "NOT":
                    code.splice(i, 2, [ "T" ]);
                    return true;
                }
                if (el[0] == "CONST" && el[1] === false) {
                    code.splice(i, 1, [ "NIL" ]);
                    return true;
                }
            }
            if ((el[0] == "CONST" && constantp(el[1])) || el[0] == "T") {
                switch (code[i+1][0]) {
                  case "FJUMP":
                    code.splice(i, 2);
                    return true;
                  case "FJUMPK":
                    code.splice(i + 1, 1);
                    return true;
                  case "TJUMP":
                    code.splice(i, 2, [ "JUMP", code[i+1][1] ]);
                    return true;
                  case "TJUMPK":
                    code.splice(i + 1, 1, [ "JUMP", code[i+1][1] ]);
                    return true;
                  case "NOT":
                    code.splice(i, 2, [ "NIL" ]);
                    return true;
                }
                if (el[0] == "CONST" && el[1] === true) {
                    code.splice(i, 1, [ "T" ]);
                    return true;
                }
            }
        }
        switch (el[0]) {
          case "NIL":
            if (i+1 < code.length) {
                if (code[i+1][0] == "CONS") {
                    code.splice(i, 2, [ "LIST1" ]);
                    return true;
                }
            }
            break;
          case "LIST":
            if (el[1] === 0) {
                code.splice(i, 1, [ "NIL" ]);
                return true;
            }
          case "LIST_":
            if (i+1 < code.length) {
                if (code[i+1][0] == "CONS") {
                    code.splice(i, 2, [ el[0], el[1] + 1 ]);
                    return true;
                }
                if (code[i+1][0] == "LIST_") {
                    code.splice(i, 2, [ el[0], el[1] + code[i+1][1] - 1 ]);
                    return true;
                }
            }
            break;
          case "CONS":
            if (i+1 < code.length) {
                if (code[i+1][0] == "CONS") {
                    code.splice(i, 2, [ "LIST_", 3 ]);
                    return true;
                }
            }
            break;
          case "XARGS":
            if (!el[2] && !el[4] && !el[5]) {
                // XARGS with no &optional or &key; we can switch to
                // simpler ARGS instructions. &aux will work if
                // there's at least one required argument (el[1] or
                // el[3]), otherwise we need FRAME too.
                if (el[1] || el[3]) {
                    code.splice(i, 1, [ el[3] ? "ARG_" : "ARGS", el[1] ]);
                } else {
                    code.splice(i, 1, [ "ARGS", 0 ], [ "FRAME" ]);
                }
                return true;
            }
            break;
        }
        if (i+3 < code.length && (code[i+0][0] === "NIL" &&
                                  code[i+1][0] === "VAR" &&
                                  code[i+2][0] === "NIL" &&
                                  code[i+3][0] === "VAR")) {
            code.splice(i, 4, [ "NULLS", 2 ]);
            return true;
        }
        if (i+2 < code.length && (code[i+0][0] === "NIL" &&
                                  code[i+1][0] === "VAR" &&
                                  code[i+2][0] === "NULLS")) {
            code.splice(i, 3, [ "NULLS", 1 + code[i+2][1] ]);
            return true;
        }
        if (i+2 < code.length && (code[i+0][0] === "NULLS" &&
                                  code[i+1][0] === "NIL" &&
                                  code[i+2][0] === "VAR")) {
            code.splice(i, 3, [ "NULLS", 1 + code[i+0][1] ]);
            return true;
        }
        if (i+1 < code.length && (code[i+0][0] === "NULLS" &&
                                  code[i+1][0] === "NULLS")) {
            code.splice(i, 2, [ "NULLS", code[i+0][1] + code[i+1][1] ]);
            return true;
        }
        if (i+1 < code.length && (code[i+0][0] === "LSET" &&
                                  code[i+1][0] === "POP")) {
            code[i+0][0] = "LSETPS";
            code.splice(i+1, 1);
            return true;
        }
        if (i+1 < code.length && (code[i+0][0] === "LSETPS" &&
                                  code[i+1][0] === "JUMP")) {
            let idx = find_target(code, code[i+1][1]);
            if (idx && (code[idx][0] === "LVAR" &&
                        code[idx][1] === code[i][1] &&
                        code[idx][2] === code[i][2])) {
                let nt = new LispSymbol();
                code[i][0] = "LSET";
                code[i+1] = [ "JUMP", nt ];
                code.splice(idx+1, 0, nt);
                return true;
            }
        }
        if (i+1 < code.length && (code[i+0][0] === "LSETPS" &&
                                  code[i+1][0] === "LVAR" &&
                                  code[i+0][1] === code[i+1][1] &&
                                  code[i+0][2] === code[i+1][2])) {
            code[i][0] = "LSET";
            code.splice(i+1, 1);
            return true;
        }
        if (i+1 < code.length && code[i][0] === "NOT") {
            if (code[i+1][0] === "TJUMP") {
                code.splice(i, 2, [ "FJUMP", code[i+1][1] ]);
                return true;
            }
            if (code[i+1][0] === "FJUMP") {
                code.splice(i, 2, [ "TJUMP", code[i+1][1] ]);
                return true;
            }
        }
        if (i+1 < code.length &&
            (code[i+1][0] === "VALUES" &&
             code[i+1][1] === 1 &&
             (/^C[AD]{1,4}R$/.test(code[i][0]) ||
              SINGLE_VALUE_OPS.includes(code[i][0])))) {
            code.splice(i+1, 1); // drop VALUES 1
            return true;
        }
        // unsafe.
        // if (code[i][0] === "LRET") {
        //     let tgt = find_target(code, code[i][1]);
        //     if (tgt && code[tgt][0] === "RET") {
        //         code.splice(i, 1, [ "RET" ]);
        //         return true;
        //     }
        // }
    }
    return function optimize(code) {
        let pass = 0;
        while (pass < 2) {
            var changed = false;
            for (var i = 0; i < code.length; ++i)
                if (optimize1(code, i, pass)) --i, changed = true;
            if (!changed) pass++;
        }
    };
})();

function constantp(x) {
    return x === true
        || x === false
        || typeof x == "number"
        || typeof x == "string"
        || x instanceof RegExp
        || x instanceof LispChar
        || x instanceof LispSymbol
        || x instanceof LispHash
        || x instanceof LispClosure
        || x instanceof LispArray
        || x instanceof LispStruct
        || x instanceof LispStdInstance
        || x instanceof LispPackage
        || x instanceof LispMutex
        || x instanceof LispProcess
        || Array.isArray(x);
}

function op_has_label(op) {
    if (typeof op === "function") {
        op = OP_RUN.indexOf(op);
    }
    switch (op) {
      case OP.JUMP: case "JUMP":
      case OP.TJUMP: case "TJUMP":
      case OP.FJUMP: case "FJUMP":
      case OP.LRET: case "LRET":
      case OP.LJUMP: case "LJUMP":
      case OP.UPOPEN: case "UPOPEN":
      case OP.SAVE: case "SAVE":
      case OP.CATCH: case "CATCH":
      case OP.TJUMPK: case "TJUMPK":
      case OP.FJUMPK: case "FJUMPK":
      case OP.CASE: case "CASE":
        return true;
    }
}

function assemble(code) {
    optimize(code);
    let ret = [];
    for (let i = 0; i < code.length; ++i) {
        let el = code[i];
        if (el instanceof LispSymbol) {
            el.value = ret.length;
        } else {
            let op = OP[el[0]];
            let args = el.slice(1);
            if (args.length != OP_LEN[op]) {
                console.log("FUCKED UP");
                debugger;
            }
            ret.push(op, ...args);
        }
    }
    for (let i = 0; i < ret.length;) {
        let op = ret[i];
        ret[i] = OP_RUN[op];
        i++;
        switch (op) {
          case OP.FN:
            ret[i] = assemble(ret[i]);
            break;
          default:
            if (op_has_label(op)) {
                if (Array.isArray(ret[i])) {
                    ret[i].forEach((sym, i, a) => a[i] = sym.value);
                } else {
                    ret[i] = ret[i].value;
                }
            }
        }
        i += OP_LEN[op];
    }
    return ret;
}

function relocate(code, offset) {
    for (let i = 0; i < code.length;) {
        let op = code[i++];
        if (typeof op === "function") {
            op = OP_RUN.indexOf(op);
        }
        if (op_has_label(op)) {
            if (Array.isArray(code[i])) {
                code[i].forEach((addr, i, a) => a[i] = addr + offset);
            } else {
                code[i] += offset;
            }
        }
        i += OP_LEN[op];
    }
    return code;
}

let INDENT_LEVEL = 8;

function indent(level) {
    return repeat_string(' ', level * INDENT_LEVEL);
}

function dump(thing, dumped = new Map()) {
    let cache = new Map();
    (function walk(thing){
        if (thing instanceof LispCons) {
            if (cache.has(thing)) {
                cache.set(thing, cache.get(thing) + 1);
            } else {
                cache.set(thing, 1);
                walk(thing.car);
                walk(thing.cdr);
            }
        }
        else if (Array.isArray(thing)) {
            if (cache.has(thing)) {
                cache.set(thing, cache.get(thing) + 1);
            } else {
                cache.set(thing, 1);
                thing.forEach(walk);
            }
        }
    })(thing);
    let ref = dumped.size;
    return function idump(thing) {
        if (thing === false) return "NIL";
        if (thing === true) return "T";
        if (typeof thing === "string") return JSON.stringify(LispChar.sanitize(thing));
        if (thing instanceof RegExp) return "#" + thing;
        if (LispSymbol.is(thing)) {
            if (thing.pak === KEYWORD_PACK) return ":" + thing.name;
            if (thing.pak && thing.pak !== LispPackage.BASE_PACK)
                return thing.pak.name + "::" + thing.name;
            return thing.name;
        }
        if (dumped.has(thing)) {
            return "#" + dumped.get(thing) + "#";
        }
        let ret = "";
        if (cache.get(thing) > 1) {
            dumped.set(thing, ++ref);
            ret += "#" + ref + "=";
        }
        if (thing instanceof LispCons) {
            if (LispCons.car(thing) === S_QUOTE && LispCons.len(thing) == 2)
                return ret + "'" + idump(LispCons.cadr(thing));
            ret += "(";
            let first = true;
            while (thing !== false) {
                if (!first) ret += " ";
                else first = false;
                ret += idump(LispCons.car(thing));
                thing = LispCons.cdr(thing);
                if (dumped.has(thing)) {
                    ret += " . #" + dumped.get(thing);
                    break;
                }
                if (!LispCons.isList(thing)) {
                    ret += " . " + idump(thing);
                    break;
                }
            }
            return ret + ")";
        }
        if (Array.isArray(thing)) {
            return ret + `#(${thing.map(idump).join(" ")})`;
        }
        if (typeof thing === "function") {
            return "#j❰" + thing.toString().replace(/[❰❱]/g, "\\&$") + "❱";
        }
        return String(thing);
    }(thing);
}

export function disassemble(code) {
    let lab = 0;
    let dump_cache = new Map();
    function disassemble(code, level) {
        let labels = Object.create(null);
        for (let i = 0; i < code.length;) {
            let op = code[i++];
            if (typeof op === "function") {
                op = OP_RUN.indexOf(op);
            }
            if (op_has_label(op)) {
                let addr = code[i];
                if (Array.isArray(addr)) {
                    addr.forEach(addr => {
                        if (!labels[addr]) {
                            labels[addr] = LispSymbol.get("L" + (++lab));
                        }
                    });
                } else {
                    if (!labels[addr]) {
                        labels[addr] = LispSymbol.get("L" + (++lab));
                    }
                }
            }
            i += OP_LEN[op];
        }
        let output = "";
        for (let i = 0; i < code.length;) {
            let l = labels[i] || "";
            let op = code[i++];
            if (typeof op === "function") {
                op = OP_RUN.indexOf(op);
            }
            if (l) l += ":";
            let data;
            let opcode = OP_REV[op];
            switch (op) {
              case OP.FN:
                opcode = "FN " + dump(code[i + 1]);
                data = "\n" + disassemble(code[i], level + 1);
                break;
              case OP.CONST:
                data = dump(code[i], dump_cache);
                break;
              default:
                if (op_has_label(op)) {
                    if (Array.isArray(code[i])) {
                        data = dump(code[i].map(addr => labels[addr])) +
                            code.slice(i + 1, i + OP_LEN[op]).map(el =>
                                "\n" + pad_string("", INDENT_LEVEL * (level + 2)) + "... "
                                    + dump(el)).join("");
                    } else {
                        data = [labels[code[i]], ...code.slice(i + 1, i + OP_LEN[op])].map(el =>
                            pad_string(dump(el), 8)).join("");
                    }
                    break;
                }
                data = code.slice(i, i + OP_LEN[op]).map(el =>
                    pad_string(dump(el), 8)).join("");
            }
            var line = pad_string(l, INDENT_LEVEL)
                + indent(level)
                + pad_string(opcode, INDENT_LEVEL)
                + data;
            if (output) output += "\n";
            output += line;
            i += OP_LEN[op];
        }
        return output;
    };
    return disassemble(code, 0);
}

function dig_references(data) {
    let seen = new Map();
    let refd = new Map();
    function mark(obj) {
        let saved = seen.get(obj);
        if (!saved) {
            seen.set(obj, { count: 1 });
            return true;
        }
        if (++saved.count === 2) {
            refd.set(obj, {});
        }
        return false;
    }
    data.forEach(function dig(val){
        if (typeof val === "string") {
            mark(val);
        }
        else if (val instanceof LispSymbol) {
            if (mark(val)) {
                if (val.pak) {
                    dig(val.pak);
                }
            }
        }
        else if (val instanceof LispPackage) {
            mark(val);
        }
        else if (val instanceof LispChar) {
            mark(val);
        }
        else if (val instanceof RegExp) {
            mark(val);
        }
        else if (val instanceof LispCons) {
            if (mark(val)) {
                dig(val.car);
                dig(val.cdr);
            }
        }
        else if (val instanceof Array) {
            if (mark(val)) {
                val.forEach(el => dig(el));
            }
        }
        else if (val instanceof LispHash && !val.weak) {
            if (mark(val)) {
                val.data.entries().forEach(([ key, val ]) => {
                    dig(key);
                    dig(val);
                });
            }
        }
    });
    return refd;
}

function serialize_const(val, cache, refd) {
    function should_cache(val) {
        return refd && refd.has(val);
    }
    function maybe_cached(val) {
        return cache?.has(val) ? `$(${cache.get(val)})` : null;
    }
    function just_cached(val) {
        if (should_cache(val)) {
            cache.set(val, cache.size());
            return true;
        }
        return false;
    }
    return function dump(val) {
        if (val === false) return "!1";
        if (val === true) return "!0";
        if (val instanceof LispSymbol) {
            let q = maybe_cached(val);
            if (q) return q;
            if (val.pak) {
                let pak = dump(val.pak);
                q = just_cached(val) ? 'S' : 's';
                return q + `(${JSON.stringify(val.name)},${pak})`;
            } else {
                q = just_cached(val) ? 'S' : 's';
                return q + `(${JSON.stringify(val.name)})`;
            }
        }
        if (val instanceof LispPackage) {
            let q = maybe_cached(val);
            if (q) return q;
            q = just_cached(val) ? 'P' : 'p';
            return q + `(${JSON.stringify(val.name)})`;
        }
        if (val instanceof LispChar) {
            // for characters it doesn't make much sense, we're better
            // off not caching the objects (we do it on another level,
            // anyway - LispChar.get(ch) - so they do end up EQ)
            //
            // let q = maybe_cached(val);
            // if (q) return q;
            // q = did_cache(val) ? 'C' : 'c';
            // return q + `(${LispChar.sanitize(JSON.stringify(val.value))})`;
            return `c(${LispChar.sanitize(JSON.stringify(val.value))})`;
        }
        if (val instanceof RegExp) {
            let q = maybe_cached(val);
            if (q) return q;
            if (just_cached(val)) {
                return `V(${val.toString()})`;
            } else {
                return val.toString();
            }
        }
        if (val instanceof LispCons) {
            let q = maybe_cached(val);
            if (q) return q;
            if (just_cached(val)) {
                // We can't use LispCons.toArray here, as it's
                // possibly circular.
                let out = "L(()=>[";
                while (val !== false) {
                    out += dump(val.car);
                    if (val.cdr === false) break;
                    let q = maybe_cached(val.cdr);
                    if (q) {
                        out += ",DOT," + q;
                        break;
                    } else if (!LispCons.is(val.cdr)) {
                        out += ",DOT," + dump(val.cdr);
                        break;
                    } else {
                        val = val.cdr;
                        out += ",";
                    }
                }
                return out + "])";
            } else {
                return "l(" + LispCons.toArray(val).map(dump).join(",") + ")";
            }
        }
        if (val instanceof Array) {
            let q = maybe_cached(val);
            if (q) return q;
            if (just_cached(val)) {
                return "A(()=>[" + val.map(dump).join(",") + "])";
            } else {
                return "[" + val.map(dump).join(",") + "]";
            }
        }
        if (val instanceof LispHash) {
            if (val instanceof LispHashEqual) {
                error("Hashes with test EQUAL are not serializable");
            }
            if (val.weak) {
                error("Weak hashes are not serializable");
            }
            let q = maybe_cached(val);
            if (q) return q;
            if (just_cached(val)) {
                return `H(()=>[${[...val.data.entries()].map(dump).join(",")}])`;
            } else {
                return `h([${[...val.data.entries()].map(dump).join(",")}])`;
            }
        }
        if (typeof val === "string") {
            let q = maybe_cached(val);
            if (q) return q;
            if (just_cached(val)) {
                return `V(${LispChar.sanitize(JSON.stringify(val))})`;
            } else {
                return LispChar.sanitize(JSON.stringify(val));
            }
        }
        if (typeof val === "function") {
            let op = OP_RUN.indexOf(val);
            if (op >= 0) return String(op);
            let q = maybe_cached(val);
            if (q) return q;
            if (just_cached(val)) {
                return `V(${val.toString()})`;
            } else {
                return val.toString();
            }
        }
        if (val + "" == "[object Object]") {
            console.error("Unsupported value in bytecode serialization", val);
            error("Unsupported value in bytecode serialization");
        }
        return val + ""; // XXX: I do not like this.
    }(val);
}

function serialize(code, strip, cache) {
    let refd = cache && dig_references(code);
    code = code.map(x => serialize_const(x, cache, refd)).join(",");
    return strip ? code : "[" + code + "]";
}

export function unserialize(code) {
    var names = [], values = [], cache = [];
    names.push("s"); values.push(function(name, pak){
        if (pak != null) {
            pak = pak instanceof LispPackage ? pak : LispPackage.get(pak);
            return LispSymbol.get(name, pak);
        } else {
            return new LispSymbol(name);
        }
    });
    names.push("S"); values.push(function(name, pak){
        let sym;
        if (pak != null) {
            pak = pak instanceof LispPackage ? pak : LispPackage.get(pak);
            sym = LispSymbol.get(name, pak);
        } else {
            sym = new LispSymbol(name);
        }
        cache.push(sym);
        return sym;
    });
    names.push("p"); values.push(function(name){
        return LispPackage.get(name);
    });
    names.push("P"); values.push(function(name){
        let pak = LispPackage.get(name);
        cache.push(pak);
        return pak;
    });
    names.push("l"); values.push(function(...arg){
        return LispCons.fromArray(arg);
    });
    names.push("L"); values.push(function (arg) {
        let cons = new LispCons();
        cache.push(cons);
        let list = LispCons.fromArray(arg());
        cons.car = list.car;
        cons.cdr = list.cdr;
        return cons;
    });
    // XXX: this looks stupid for now, but I'll use it someday for
    // multi-dimensional arrays or typed vectors.
    names.push("a"); values.push(function(arg){
        return arg;
    });
    names.push("A"); values.push(function(arg){
        let array = [];
        cache.push(array);
        array.splice(0, 0, ...arg());
        return array;
    });
    names.push("c"); values.push(function(char){
        return LispChar.get(char);
    });
    names.push("C"); values.push(function(char){
        let ch = LispChar.get(char);
        cache.push(ch);
        return ch;
    });
    names.push("$"); values.push(function(index){
        return cache[index];
    });
    names.push("V"); values.push(function(value){
        cache.push(value);
        return value;
    });
    names.push("h"); values.push(function(value){
        return new LispHash(value);
    });
    names.push("H"); values.push(function(value){
        let hash = new LispHash();
        cache.push(hash);
        hash.data = new Map(value());
        return hash;
    });
    names.push("DOT"); values.push(LispCons.DOT);
    var func = new Function("return function(" + names.join(",") + "){return [" + code + "]}")();
    code = func(...values);
    instructize(code);
    return code;
}

function instructize(code) {
    //let stats = {};
    (function doit(code) {
        for (let i = 0; i < code.length;) {
            let op = code[i];
            code[i] = OP_RUN[op];
            //stats[OP_REV[op]] = (stats[OP_REV[op]] || 0) + 1;
            i++;
            if (op === OP.FN) {
                doit(code[i]);
            }
            i += OP_LEN[op];
        }
    }(code));
    //console.log(stats);
}

function find_binding(env, symbol) {
    while (env !== false) {
        let el = env.car;
        if (el instanceof LispBinding && el.symbol === symbol)
            return el;
        if (Array.isArray(el)) {
            let binding = el.find(el => el instanceof LispBinding && el.symbol === symbol);
            if (binding) return binding;
        }
        env = env.cdr;
    }
    return symbol;
}

export class LispMachine {

    static XREF = {};            // store per-file cross-reference information
    static assemble = assemble;
    static constantp = constantp;
    static relocate = relocate;
    static disassemble = disassemble;
    static serialize = serialize;
    static unserialize = unserialize;
    static serialize_const = serialize_const;
    static dump = dump;

    constructor(pm) {
        this.code = null;
        this.pc = -1;
        this.stack = null;
        this.env = false;
        this.denv = pm ? pm.denv : false;
        this.n_args = null;
        this.status = STATUS_RUNNING;
        this.process = null;
        this.f = null;
    }

    find_dvar(symbol) {
        if (symbol.global() && !symbol.special()) return symbol;
        return find_binding(this.denv, symbol);
    }

    gvar(symbol) {
        return want_bound(symbol, this.find_dvar(symbol).value);
    }

    gset(symbol, val) {
        this.find_dvar(symbol).value = val;
    }

    dynpush(thing) {
        this.denv = new LispCons(thing, this.denv);
    }

    bind(symbol, i) {
        let frame = this.env.car;
        this.dynpush(new LispBinding(symbol, frame[i]));
    }

    push(v) {
        this.stack.push(v);
    }

    pop() {
        return this.stack.pop();
    }

    pop_frame(n) {
        return this.stack.pop_frame(n);
    }

    pop_number() {
        var n = this.pop();
        if (typeof n === "number") return n;
        return error("Number expected, got " + dump(n), n);
    }

    pop_integer() {
        var n = this.pop();
        if (Number.isInteger(n)) return n;
        return error("Integer expected, got " + dump(n), n);
    }

    mkret(pc) {
        return new LispRet(this, pc);
    }

    mkcont() {
        return new LispCC(this);
    }

    top() {
        return this.stack.top();
    }

    loop() {
        try {
            while (this.pc >= 0 && this.pc < this.code.length) {
                this.code[this.pc++](this);
            }
        } catch(ex) {
            if (ex instanceof LispPrimitiveError) {
                var pe = LispSymbol.get("PRIMITIVE-ERROR", LispPackage.get("SL"));
                if (pe && pe.function) {
                    this._callnext(pe.function, ["~A", ex.message]);
                    return this.loop();
                }
            } else {
                console.log(ex);
                console.log(this.backtrace());
            }
        }
        return this.stack.sp > 0 && !(this.stack.top() instanceof LispRet) ? this.pop() : false;
    }

    atomic_call(closure, args) {
        // stop the world, call closure, resume the world
        var save_code = this.code;
        var save_env = this.env;
        var save_denv = this.denv;
        var save_stack = this.stack;
        var save_nargs = this.n_args;
        var save_pc = this.pc;
        var save_f = this.f;
        this.code = closure.code;
        this.env = closure.env;
        this.stack = new LispStack().restore([ this.mkret(-1) ].concat(args));
        this.n_args = args.length;
        this.pc = 0;
        this.f = closure;
        try {
            return this.loop();
        } finally {
            this.f = save_f;
            this.pc = save_pc;
            this.n_args = save_nargs;
            this.stack = save_stack;
            this.denv = save_denv;
            this.env = save_env;
            this.code = save_code;
        }
    }

    _exec(code) {
        this.code = code;
        this.env = false;
        this.stack = new LispStack();
        this.pc = 0;
        this.f = null;
        return this.loop();
    }

    _callnext(closure, args) {
        if (args) {
            this.push(this.mkret(this.pc));
            this.stack.push_frame(args);
            this.n_args = args.length;
        }
        this.code = closure.code;
        this.env = closure.env;
        this.pc = 0;
        this.f = closure;
        // must return undefined.
    }

    set_closure(closure, ...args) {
        this.stack = new LispStack().restore([ this.mkret(-1) ].concat(args));
        this.code = closure.code;
        this.env = closure.env;
        this.n_args = args.length;
        this.pc = 0;
        this.f = closure;
    }

    lisp_error(...args) {
        this._callnext(LispSymbol.get("ERROR").function, args);
    }

    run(quota) {
        while (quota-- > 0) {
            if (this.pc < 0) {
                this.status = STATUS_FINISHED;
                break;
            }
            this.code[this.pc++](this);
            if (this.status !== STATUS_RUNNING) break;
        }
    }

    dump(expr) {
        return dump(expr);
    }

    error(...args) {
        error(...args);
    }

    backtrace() {
        let stacktrace = [];
        for (let i = this.stack.sp; --i >= 0;) {
            let x = this.stack.data[i];
            if (x instanceof LispRet) {
                stacktrace.push([ LispSymbol.keyword("RET"), x.f ]);
            }
        }
        return [
            LispSymbol.keyword("FUNCTION"), this.f,
            LispSymbol.keyword("STACKTRACE"), stacktrace,
        ];
    }

    fn_name(def) {
        return this.f?.name || def;
    }

}

Object.assign(LispMachine.prototype, {
    LispSymbol,
    LispPackage,
    LispCons,
    LispHash,
    LispProcess,
    Values,
});

function frame(env, i) {
    while (i > 0) env = env.cdr, i--;
    return env.car;
}

function rewind(env, i) {
    while (i > 0) env = env.cdr, i--;
    return env;
}

function eq(a, b) {
    return (a === S_NIL && b === false)
        || (a === false && b === S_NIL)
        || (a === S_T && b === true)
        || (a === true && b === S_T)
        || a === b;
}

function error(msg) {
    throw new LispPrimitiveError(msg);
}

export var OP_RUN = [
    /*OP.NOP*/
    () => {},

    /*OP.LVAR*/
    (m) => {
        let i = m.code[m.pc++];
        let j = m.code[m.pc++];
        m.push(frame(m.env, i)[j]);
    },

    /*OP.LSET*/
    (m) => {
        let i = m.code[m.pc++];
        let j = m.code[m.pc++];
        frame(m.env, i)[j] = m.top();
    },

    /*OP.GVAR*/
    (m) => {
        let name = m.code[m.pc++];
        m.push(m.gvar(name));
    },

    /*OP.GSET*/
    (m) => {
        let name = m.code[m.pc++];
        m.gset(name, m.top());
    },

    /*OP.BIND*/
    (m) => {
        let name = m.code[m.pc++];
        let i = m.code[m.pc++];
        m.bind(name, i);
    },

    /*OP.FGVAR*/
    (m) => {
        let name = m.code[m.pc++];
        let f = name.function;
        if (!f) {
            //console.error("Undefined function", name);
            error(`Undefined function ${dump(name)}`);
        }
        m.push(f);
    },

    /*OP.FGSET*/
    (m) => {
        let name = m.code[m.pc++];
        name.function = m.top();
    },

    /*OP.POP*/
    (m) => {
        --m.stack.sp;
    },

    /*OP.CONST*/
    (m) => {
        let val = m.code[m.pc++];
        m.push(val);
    },

    /*OP.JUMP*/
    (m) => {
        let addr = m.code[m.pc++];
        m.pc = addr;
    },

    /*OP.TJUMP*/
    (m) => {
        let addr = m.code[m.pc++];
        if (m.pop() !== false) m.pc = addr;
    },

    /*OP.FJUMP*/
    (m) => {
        let addr = m.code[m.pc++];
        if (m.pop() === false) m.pc = addr;
    },

    /*OP.BLOCK*/
    (m) => {
        // this is moderately tricky: we can't do
        //   m.env = new LispCons([ new LispLongRet(m) ], m.env);
        // I'll let you figure out why.
        let frame = [];
        m.env = new LispCons(frame, m.env);
        frame[0] = new LispLongRet(m);
    },

    /*OP.LJUMP*/
    (m) => {
        let addr = m.code[m.pc++];
        let fr = m.code[m.pc++];
        frame(m.env, fr)[0].run(m, addr);
    },

    /*OP.LRET*/
    (m) => {
        let addr = m.code[m.pc++];
        let fr = m.code[m.pc++];
        let retval = m.stack.pop_ret();
        let bret = frame(m.env, fr)[0];
        bret.run(m, addr, retval);
    },

    /*OP.NOT*/
    (m) => {
        m.push(m.pop() === false);
    },

    /*OP.SETCC*/
    (m) => {
        let retval = m.n_args === 0 ? false
            : m.n_args === 1 ? m.stack.pop_ret()
            : error(`Too many arguments in continuation call (${m.n_args})`);
        // m.env *is* the continuation object (class LispCC above).
        m.env.run(m);
        // top of stack is expected to contain a return object (class
        // LispRet) that will reinstate the code and address that
        // call/cc was returing to.
        m.stack.pop().run(m, retval);
    },

    /*OP.SAVE*/
    (m) => {
        let addr = m.code[m.pc++];
        m.push(m.mkret(addr));
    },

    /*OP.RET*/
    (m) => {
        // using m.stack directly, rather than m.pop, since we'd like
        // to keep multiple values around for the caller.
        let retval = m.stack.pop_ret();

        // Normally this would suffice:
        //
        //     m.stack.pop_ret().run(m, retval);
        //
        // but in some pathological situations (thanks Paul Dietz!),
        // coupled with some optimizations that we might do, some
        // values could remain lingering on the stack before the
        // LispRet object, so let's dig for it. It doesn't seem to hit
        // performance.

        let ret;
        do {
            ret = m.stack.pop_ret();
        } while (!(ret instanceof LispRet));
        ret.run(m, retval);
    },

    /*OP.CALL*/
    (m) => {
        let count = m.code[m.pc++];
        let arg = m.pop();
        let closure = arg instanceof LispSymbol ? arg.function : arg;
        if (!(closure instanceof LispClosure))
            error("OP.CALL invalid function: " + dump(arg));
        m.n_args = count;
        m.code = closure.code;
        m.env = closure.env;
        m.pc = 0;
        m.f = closure;
    },

    /*OP.UPOPEN*/
    (m) => {
        let addr = m.code[m.pc++];
        let c = new LispCleanup(m, addr);
        m.dynpush(c);
    },

    /*OP.UPEXIT*/
    (m) => {
        // no need to run it, we're already in
        // the right place.  just discard.
        m.denv = m.denv.cdr;
        m.push(() => {});
    },

    /*OP.UPCLOSE*/
    (m) => {
        m.pop()();
    },

    /*OP.CATCH*/
    (m) => {
        let addr = m.code[m.pc++];
        let c = new LispCatch(m, addr, m.pop());
        m.dynpush(c);
    },

    /*OP.THROW*/
    (m) => {
        let val = m.stack.pop_ret();
        let tag = m.pop();
        let p = m.denv;
        while (p) {
            let el = p.car;
            if (el instanceof LispCatch && eq(el.tag, tag)) {
                el.run(m, val);
                return;
            }
            p = p.cdr;
        }
        error("CATCH tag not found " + dump(tag));
    },

    /*OP.LET*/
    (m) => {
        let count = m.code[m.pc++];
        m.env = new LispCons(m.pop_frame(count), m.env);
    },

    /*OP.ARGS*/
    (m) => {
        let count = m.code[m.pc++];
        if (count !== m.n_args) {
            console.error(m.f);
            error("Wrong number of arguments - expecting " + count + ", got " + m.n_args);
        }
        if (count) m.env = new LispCons(m.pop_frame(count), m.env);
    },

    /*OP.ARG_*/
    (m) => {
        let count = m.code[m.pc++];
        let passed = m.n_args;
        if (passed < count) {
            console.error(m.f);
            error("Insufficient number of arguments");
        }
        let p = false;
        while (passed-- > count) p = new LispCons(m.pop(), p);
        let frame = m.pop_frame(count);
        frame.push(p);
        m.env = new LispCons(frame, m.env);
    },

    /*OP.FRAME*/
    (m) => {
        m.env = new LispCons([], m.env);
    },

    /*OP.VAR*/
    (m) => {
        m.env.car.push(m.pop());
    },

    /*OP.VARS*/
    (m) => {
        let count = m.code[m.pc++];
        let a = m.env.car, n = a.length;
        while (--count >= 0) a[n + count] = m.pop();
    },

    /*OP.UNFR*/
    (m) => {
        let lex = m.code[m.pc++];
        let spec = m.code[m.pc++];
        if (lex) m.env = rewind(m.env, lex);
        if (spec) m.denv = rewind(m.denv, spec);
    },

    /*OP.FN*/
    (m) => {
        let code = m.code[m.pc++];
        let name = m.code[m.pc++];
        m.push(new LispClosure(code, name, m.env));
    },

    /*OP.PRIM*/
    (m) => {
        let name = m.code[m.pc++];
        let nargs = m.code[m.pc++];
        let ret = name.primitive(m, nargs);
        if (ret instanceof Promise) {
            m.process.pause();
        } else if (ret !== undefined) {
            m.push(ret);
        }
    },

    /*OP.NIL*/
    (m) => {
        m.push(false);
    },

    /*OP.T*/
    (m) => {
        m.push(true);
    },

    /*OP.CONS*/
    (m) => {
        let b = m.pop(), a = m.pop();
        m.push(new LispCons(a, b));
    },

    /*OP.LIST*/
    (m) => {
        let count = m.code[m.pc++];
        let p = false, n = count;
        while (n-- > 0) p = new LispCons(m.pop(), p);
        m.push(p);
    },

    /*OP.LIST_*/
    (m) => {
        let count = m.code[m.pc++];
        let p = m.pop(), n = count;
        while (--n > 0) p = new LispCons(m.pop(), p);
        m.push(p);
    },

    /*OP.CC*/
    (m) => {
        m.push(new LispClosure(CC_CODE, false, m.mkcont()));
    },

    /*OP.CAR*/
    (m) => {
        m.push(LispCons.car(m.pop()));
    },

    /*OP.CDR*/
    (m) => {
        m.push(LispCons.cdr(m.pop()));
    },

    /*OP.CAAR*/
    (m) => {
        m.push(LispCons.caar(m.pop()));
    },

    /*OP.CADR*/
    (m) => {
        m.push(LispCons.cadr(m.pop()));
    },

    /*OP.CDAR*/
    (m) => {
        m.push(LispCons.cdar(m.pop()));
    },

    /*OP.CDDR*/
    (m) => {
        m.push(LispCons.cddr(m.pop()));
    },

    /*OP.CAAAR*/
    (m) => {
        m.push(LispCons.caaar(m.pop()));
    },

    /*OP.CAADR*/
    (m) => {
        m.push(LispCons.caadr(m.pop()));
    },

    /*OP.CADAR*/
    (m) => {
        m.push(LispCons.cadar(m.pop()));
    },

    /*OP.CADDR*/
    (m) => {
        m.push(LispCons.caddr(m.pop()));
    },

    /*OP.CDAAR*/
    (m) => {
        m.push(LispCons.cdaar(m.pop()));
    },

    /*OP.CDADR*/
    (m) => {
        m.push(LispCons.cdadr(m.pop()));
    },

    /*OP.CDDAR*/
    (m) => {
        m.push(LispCons.cddar(m.pop()));
    },

    /*OP.CDDDR*/
    (m) => {
        m.push(LispCons.cdddr(m.pop()));
    },

    /*OP.CAAAAR*/
    (m) => {
        m.push(LispCons.caaaar(m.pop()));
    },

    /*OP.CAAADR*/
    (m) => {
        m.push(LispCons.caaadr(m.pop()));
    },

    /*OP.CAADAR*/
    (m) => {
        m.push(LispCons.caadar(m.pop()));
    },

    /*OP.CAADDR*/
    (m) => {
        m.push(LispCons.caaddr(m.pop()));
    },

    /*OP.CADAAR*/
    (m) => {
        m.push(LispCons.cadaar(m.pop()));
    },

    /*OP.CADADR*/
    (m) => {
        m.push(LispCons.cadadr(m.pop()));
    },

    /*OP.CADDAR*/
    (m) => {
        m.push(LispCons.caddar(m.pop()));
    },

    /*OP.CADDDR*/
    (m) => {
        m.push(LispCons.cadddr(m.pop()));
    },

    /*OP.CDAAAR*/
    (m) => {
        m.push(LispCons.cdaaar(m.pop()));
    },

    /*OP.CDAADR*/
    (m) => {
        m.push(LispCons.cdaadr(m.pop()));
    },

    /*OP.CDADAR*/
    (m) => {
        m.push(LispCons.cdadar(m.pop()));
    },

    /*OP.CDADDR*/
    (m) => {
        m.push(LispCons.cdaddr(m.pop()));
    },

    /*OP.CDDAAR*/
    (m) => {
        m.push(LispCons.cddaar(m.pop()));
    },

    /*OP.CDDADR*/
    (m) => {
        m.push(LispCons.cddadr(m.pop()));
    },

    /*OP.CDDDAR*/
    (m) => {
        m.push(LispCons.cdddar(m.pop()));
    },

    /*OP.CDDDDR*/
    (m) => {
        m.push(LispCons.cddddr(m.pop()));
    },

    /*OP.PROGV*/
    (m) => {
        let values = m.pop(), count = 0, frame = [];
        for (let names = m.pop(); names !== false; names = LispCons.cdr(names), count++) {
            let name = LispCons.car(names);
            let val = undefined;
            if (values !== false) {
                val = LispCons.car(values);
                values = LispCons.cdr(values);
            }
            frame.push(new LispBinding(name, val));
        }
        m.dynpush(frame);
    },

    /*OP.NULLS*/
    (m) => {
        let n = m.code[m.pc++];
        while (n > 0) m.env.car.push(false), --n;
    },

    /*OP.LSETPS*/
    (m) => {
        let i = m.code[m.pc++];
        let j = m.code[m.pc++];
        frame(m.env, i)[j] = m.pop();
    },

    /*OP.XARGS*/
    (m) => {
        let required = m.code[m.pc++];
        let optional = m.code[m.pc++];
        let rest = m.code[m.pc++];
        let key = m.code[m.pc++];
        let allow_other_keys = m.code[m.pc++];
        let kl = key ? key.length : 0;
        let n = m.n_args;
        let frame_len = required + 2 * optional + rest + 2 * kl;
        if (n < required) {
            error(`${dump(m.fn_name('XARGS'))}: Expecting at least ${required} arguments`);
        }
        if (!(rest || key || allow_other_keys) && n > (required + optional)) {
            error(`${dump(m.fn_name('XARGS'))}: Expecting at most ${required + optional} arguments`);
        }
        let frame = new Array(frame_len).fill(false);
        let stack = m.stack.pop_frame(n);
        let i = 0;
        let index = 0;
        while (required-- > 0) {
            frame[index++] = stack[i++];
        }
        while (optional-- > 0 && i < n) {
            frame[index++] = true; // argument-passed-p
            frame[index++] = stack[i++];
        }
        if (i < n) {
            if (rest) {
                frame[index++] = LispCons.fromArray(stack, i);
            }
            if (kl) {
                if ((n - i) & 1) {
                    error(`${dump(m.fn_name('XARGS'))}: Odd number of &key arguments`);
                }
                let unknown = false, s_aok_seen = false;
                while (i < n) {
                    let argname = stack[i++], argval = stack[i++];
                    if (argname === S_ALLOW_OTHER_KEYS) {
                        if (!s_aok_seen) {
                            s_aok_seen = true;
                            if (allow_other_keys === false) {
                                allow_other_keys = argval;
                            }
                        }
                    }
                    let ki = key.indexOf(argname);
                    if (ki < 0) {
                        if (argname !== S_ALLOW_OTHER_KEYS) {
                            unknown = new LispCons(argname, unknown);
                        }
                    } else if (!frame[index + (ki <<= 1)]) {
                        frame[index + ki] = true;
                        frame[index + ki + 1] = argval;
                    }
                }
                if (allow_other_keys === false && unknown !== false) {
                    error(`XARGS: Unknown keyword arguments: ${LispCons.toArray(unknown).map(dump).join(", ")}`);
                }
            }
        }
        m.env = new LispCons(frame, m.env);
    },

    /*OP.LPOP*/
    (m) => {
        let i = m.code[m.pc++];
        let j = m.code[m.pc++];
        let fr = frame(m.env, i);
        let lst = fr[j];
        if (lst === false) {
            m.push(false);
        } else if (lst instanceof LispCons) {
            fr[j] = lst.cdr;
            m.push(lst.car);
        } else {
            error(`Expecting cons cell in LPOP`);
        }
    },

    /*OP.EQ*/
    (m) => {
        m.push(eq(m.pop(), m.pop()));
    },

    /*OP.GLPOP*/
    (m) => {
        let sym = m.code[m.pc++];
        let binding = m.find_dvar(sym);
        let lst = want_bound(sym, binding.value);
        if (lst === false) {
            m.push(false);
        } else if (lst instanceof LispCons) {
            binding.value = lst.cdr;
            m.push(lst.car);
        } else {
            error(`Expecting cons cell in GLPOP`);
        }
    },

    /*OP.TJUMPK*/
    (m) => {
        let addr = m.code[m.pc++];
        if (m.top() === false) {
            --m.stack.sp;
        } else {
            m.pc = addr;
        }
    },

    /*OP.FJUMPK*/
    (m) => {
        let addr = m.code[m.pc++];
        if (m.top() === false) {
            --m.stack.sp;
            m.pc = addr;
        }
    },

    /*OP.VALUES*/
    (m) => {
        let nargs = m.code[m.pc++];
        if (nargs === 1) {
            m.top();            // converts to one_value
        } else {
            m.stack.set_values(nargs);
        }
    },

    /*OP.MVB*/
    (m) => {
        let n = m.code[m.pc++];
        let frame = m.stack.pop_values();
        m.env = new LispCons(frame, m.env);
        while (frame.length < n) frame.push(false);
        frame.length = n;
    },

    /*OP.SELF*/
    (m) => {
        let count = m.code[m.pc++];
        if (count < 0) {
            count = -count - 1;
            let arg = m.pop();
            while (arg !== false) {
                m.push(LispCons.car(arg));
                arg = arg.cdr;
                count++;
            }
        }
        m.n_args = count;
        m.env = m.f.env;
        m.pc = 0;
    },

    /*OP.ADD*/
    (m) => {
        m.push(m.pop_number() + m.pop_number());
    },

    /*OP.SUB*/
    (m) => {
        m.push(-m.pop_number() + m.pop_number());
    },

    /*OP.INC*/
    (m) => {
        m.push(m.pop_number() + 1);
    },

    /*OP.DEC*/
    (m) => {
        m.push(m.pop_number() - 1);
    },

    /*OP.LT*/
    (m) => {
        m.push(m.pop_number() > m.pop_number());
    },

    /*OP.LTE*/
    (m) => {
        m.push(m.pop_number() >= m.pop_number());
    },

    /*OP.GT*/
    (m) => {
        m.push(m.pop_number() < m.pop_number());
    },

    /*OP.GTE*/
    (m) => {
        m.push(m.pop_number() <= m.pop_number());
    },

    /*OP.NUMEQ*/
    (m) => {
        m.push(m.pop_number() === m.pop_number());
    },

    /*OP.NUMNEQ*/
    (m) => {
        m.push(m.pop_number() !== m.pop_number());
    },

    /*OP.PLUSP*/
    (m) => {
        m.push(m.pop_number() > 0);
    },

    /*OP.MINUSP*/
    (m) => {
        m.push(m.pop_number() < 0);
    },

    /*OP.APPLY*/
    (m) => {
        let count = m.code[m.pc++];
        let arg = m.pop();
        let closure = arg instanceof LispSymbol ? arg.function : arg;
        if (!(closure instanceof LispClosure))
            error("OP.APPLY invalid function: " + dump(arg));
        arg = m.pop();          // rest arguments
        while (arg !== false) {
            m.push(LispCons.car(arg));
            arg = arg.cdr;
            count++;
        }
        m.n_args = count - 1;
        m.code = closure.code;
        m.env = closure.env;
        m.pc = 0;
        m.f = closure;
    },

    /*OP.NARGS*/
    (m) => {
        let count = m.code[m.pc++];
        if (count < 0) {
            count = -count - 1;
            let arg = m.pop();
            while (arg !== false) {
                m.push(LispCons.car(arg));
                arg = arg.cdr;
                count++;
            }
        }
        m.n_args = count;
    },

    /*OP.BAND*/
    (m) => {
        let num2 = m.pop_integer();
        let num1 = m.pop_integer();
        m.push(num1 & num2);
    },

    /*OP.BIOR*/
    (m) => {
        let num2 = m.pop_integer();
        let num1 = m.pop_integer();
        m.push(num1 | num2);
    },

    /*OP.BXOR*/
    (m) => {
        let num2 = m.pop_integer();
        let num1 = m.pop_integer();
        m.push(num1 ^ num2);
    },

    /*OP.BASH*/
    (m) => {
        let num2 = m.pop_integer();
        let num1 = m.pop_integer();
        m.push(num2 < 0 ? (num1 >> -num2) :
               num2 > 0 ? (num1 << num2) :
               num1);
    },

    /*OP.BCNT*/
    (m) => {
        let num = m.pop_integer(), count = 0;
        while (num) num &= num - 1, ++count;
        m.push(count);
    },

    /*OP.BNOT*/
    (m) => {
        m.push(~m.pop_integer());
    },

    /*OP.LDB*/
    (m) => {
        let shift = m.code[m.pc++];
        let mask = m.code[m.pc++];
        m.push((m.pop_integer() >> shift) & mask);
    },

    /*OP.DPB*/
    (m) => {
        let shift = m.code[m.pc++];
        let mask = m.code[m.pc++];
        let integer = m.pop_integer();
        let newbyte = m.pop_integer();
        m.push((integer & ~(mask << shift)) | ((newbyte & mask) << shift));
    },

    /*OP.CASE*/
    (m) => {
        let jumptable = m.code[m.pc++];
        let cases = m.code[m.pc++];
        let value = m.pop();
        let idx = cases.indexOf(value) + 1;
        if (idx === 0) {
            m.push(value);
            m.push(cases);
        }
        m.pc = jumptable[idx];
    },

    /*OP.LIST1*/
    (m) => {
        m.push(new LispCons(m.pop(), false));
    },

];

var CC_CODE = [ OP_RUN[OP.SETCC] ];
