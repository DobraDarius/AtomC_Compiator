#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <stdarg.h>

/* ─────────────────────────────────────────────
   MACRO: safe allocation
   ───────────────────────────────────────────── */
#define SAFEALLOC(var,Type) \
    if((var=(Type*)malloc(sizeof(Type)))==NULL) \
        err("not enough memory")

/* ─────────────────────────────────────────────
   TOKEN CODES
   ───────────────────────────────────────────── */
typedef enum {
    ID, CT_INT, CT_REAL, CT_CHAR, CT_STRING,
    BREAK, CHAR, DOUBLE, ELSE, FOR, IF, INT,
    RETURN, STRUCT, VOID, WHILE,
    COMMA, SEMICOLON, LPAR, RPAR,
    LBRACKET, RBRACKET, LACC, RACC, END,
    ADD, SUB, MUL, DIV, DOT,
    AND, OR, NOT,
    ASSIGN, EQUAL, NOTEQ,
    LESS, LESSEQ, GREATER, GREATEREQ
} TokenCode;


   //TOKEN STRUCTURE
  
typedef struct _Token {
    TokenCode code;
    int line;
    union {
        char  *text;  /* ID, CT_STRING (heap-allocated) */
        long   i;     /* CT_INT, CT_CHAR                */
        double r;     /* CT_REAL                        */
    };
    struct _Token *next;
} Token;


//GLOBALS

//for list of tokens
Token *first = NULL;
Token *last  = NULL;

const char *currChar = NULL;
int lineNumber = 1;


   //ERROR HELPERS
void err(const char *fmt, ...) {
    va_list va;
    va_start(va, fmt);
    fprintf(stderr, "error: ");
    vfprintf(stderr, fmt, va);
    fputc('\n', stderr);
    va_end(va);
    exit(-1);
}

void tkerr(const Token *tk, const char *fmt, ...) {
    va_list va;
    va_start(va, fmt);
    fprintf(stderr, "error in line %d: ", tk->line);
    vfprintf(stderr, fmt, va);
    fputc('\n', stderr);
    va_end(va);
    exit(-1);
}

   //TOKEN LIST HELPERS

Token *addTk(TokenCode code) {
    Token *tk;
    SAFEALLOC(tk, Token);
    tk->code = code;
    tk->line = lineNumber;
    tk->next = NULL;
    if (last == NULL)
        first = tk;
    else
        last->next = tk;
    last = tk;
    return tk;
}

/* Allocates a null-terminated copy of [start, end) */
char *createString(const char *start, const char *end) {
    size_t len = end - start;
    char *s;
    if ((s = (char*)malloc(len + 1)) == NULL)
        err("not enough memory");
    memcpy(s, start, len);
    s[len] = '\0';
    return s;
}

/* ─────────────────────────────────────────────
   LEXER
   State map (your original numbering preserved):
     0   initial dispatcher
     1   decimal digits after first non-zero digit
     2   final: CT_INT
     3   after leading '0'  (octal / hex / real / 0)
     4   hex digits after 0x
     5   first digit of fractional part (after '.')
     6   more fractional digits
     7   after 'e'/'E'  (optional sign or digit)
     8   after exponent sign
     9   exponent digits
     10  final: CT_REAL
     11  inside CT_CHAR body (after opening ')
     12  expecting closing '
     13  final: CT_CHAR
     14  inside CT_STRING body (after opening ")
     16  final: CT_STRING
     19  identifier / keyword body
     20  final: ID / keyword
   ───────────────────────────────────────────── */
int getNextToken() {
    int state = 0;
    char ch;
    const char *pStartCh = NULL;
    Token *tk;

    while (1) {
        ch = *currChar;

        switch (state) {

        /* ════════════════════════════════════════
           STATE 0 — initial dispatcher
           Must use else-if so only ONE branch fires
           ════════════════════════════════════════ */
        case 0:
            if (ch == '\0') {
                addTk(END);
                return END;
            }
            else if (ch == '\n') { lineNumber++; currChar++; }   /* newline */
            else if (ch == ' ' || ch == '\r' || ch == '\t') { currChar++; } /* whitespace */
            /* numbers */
            else if (ch == '0')       { pStartCh = currChar++; state = 3; }
            else if (isdigit(ch))     { pStartCh = currChar++; state = 1; }
            /* literals */
            else if (ch == '\'')      { currChar++; state = 11; }
            else if (ch == '"')       { currChar++; pStartCh = currChar; state = 14; }
            /* identifiers / keywords */
            else if (isalpha(ch) || ch == '_') { pStartCh = currChar++; state = 19; }
            /* two-char operators */
            else if (ch == '&') {
                currChar++;
                if (*currChar == '&') { currChar++; addTk(AND); return AND; }
                else err("line %d: single '&' is not valid", lineNumber);
            }
            else if (ch == '|') {
                currChar++;
                if (*currChar == '|') { currChar++; addTk(OR); return OR; }
                else err("line %d: single '|' is not valid", lineNumber);
            }
            else if (ch == '!') {
                currChar++;
                if (*currChar == '=') { currChar++; addTk(NOTEQ); return NOTEQ; }
                else { addTk(NOT); return NOT; }
            }
            else if (ch == '=') {
                currChar++;
                if (*currChar == '=') { currChar++; addTk(EQUAL);  return EQUAL;  }
                else { addTk(ASSIGN); return ASSIGN; }
            }
            else if (ch == '<') {
                currChar++;
                if (*currChar == '=') { currChar++; addTk(LESSEQ); return LESSEQ; }
                else { addTk(LESS); return LESS; }
            }
            else if (ch == '>') {
                currChar++;
                if (*currChar == '=') { currChar++; addTk(GREATEREQ); return GREATEREQ; }
                else { addTk(GREATER); return GREATER; }
            }
            else if (ch == '/') {
                currChar++;
                if (*currChar == '/') {             /* line comment: consume until EOL */
                    currChar++;
                    while (*currChar != '\n' && *currChar != '\r' && *currChar != '\0')
                        currChar++;
                    /* fall back to state 0, no token emitted */
                }
                else { addTk(DIV); return DIV; }
            }
            /* single-char operators */
            else if (ch == '+') { currChar++; addTk(ADD); return ADD; }
            else if (ch == '-') { currChar++; addTk(SUB); return SUB; }
            else if (ch == '*') { currChar++; addTk(MUL); return MUL; }
            else if (ch == '.') { currChar++; addTk(DOT); return DOT; }
            /* delimiters */
            else if (ch == ',') { currChar++; addTk(COMMA);     return COMMA;     }
            else if (ch == ';') { currChar++; addTk(SEMICOLON); return SEMICOLON; }
            else if (ch == '(') { currChar++; addTk(LPAR);      return LPAR;      }
            else if (ch == ')') { currChar++; addTk(RPAR);      return RPAR;      }
            else if (ch == '[') { currChar++; addTk(LBRACKET);  return LBRACKET;  }
            else if (ch == ']') { currChar++; addTk(RBRACKET);  return RBRACKET;  }
            else if (ch == '{') { currChar++; addTk(LACC);      return LACC;      }
            else if (ch == '}') { currChar++; addTk(RACC);      return RACC;      }
            else {
                err("line %d: invalid character '%c' (0x%02x)",
                    lineNumber, ch, (unsigned char)ch);
            }
            break; /* end case 0 */

        /* ════════════════════════════════════════
           STATES 1-10: integers and reals
           ════════════════════════════════════════ */

        case 1: /* decimal digits after non-zero leading digit */
            if      (isdigit(ch))            { currChar++; }
            else if (ch == '.')              { currChar++; state = 5; }
            else if (ch == 'e' || ch == 'E') { currChar++; state = 7; }
            else                             { state = 2; }
            break;

        case 2: /* final: CT_INT */
            tk = addTk(CT_INT);
            tk->i = strtol(pStartCh, NULL, 0); /* base 0: auto 0x / octal / decimal */
            return CT_INT;

        case 3: /* after leading '0' */
            if      (ch == 'x' || ch == 'X') { currChar++; state = 4; }
            else if (ch >= '0' && ch <= '7')  { currChar++; }
            else if (ch == '8' || ch == '9')  { err("line %d: invalid octal digit '%c'", lineNumber, ch); }
            else if (ch == '.')               { currChar++; state = 5; }
            else if (ch == 'e' || ch == 'E')  { currChar++; state = 7; }
            else                              { state = 2; }
            break;

        case 4: /* hex digits after 0x */
            if (isxdigit(ch)) { currChar++; }
            else              { 
                if (currChar == pStartCh + 2) /* no hex digits after 0x */
                    err("line %d: expected hex digits after 0x", lineNumber);
                state = 2; }
            break;

        case 5: /* first fractional digit — at least one required */
            if (isdigit(ch)) { currChar++; state = 6; }
            else             { err("line %d: digit expected after '.'", lineNumber); }
            break;

        case 6: /* more fractional digits */
            if      (isdigit(ch))            { currChar++; }
            else if (ch == 'e' || ch == 'E') { currChar++; state = 7; }
            else                             { state = 10; }
            break;

        case 7: /* after 'e'/'E' */
            if      (ch == '+' || ch == '-') { currChar++; state = 8; }
            else if (isdigit(ch))            { currChar++; state = 9; }
            else { err("line %d: digit or sign expected after exponent", lineNumber); }
            break;

        case 8: /* after exponent sign — need at least one digit */
            if (isdigit(ch)) { currChar++; state = 9; }
            else             { err("line %d: digit expected after exponent sign", lineNumber); }
            break;

        case 9: /* exponent digits */
            if (isdigit(ch)) { currChar++; }
            else             { state = 10; }
            break;

        case 10: /* final: CT_REAL */
            tk = addTk(CT_REAL);
            tk->r = strtod(pStartCh, NULL);
            return CT_REAL;

        /* ════════════════════════════════════════
           STATES 11, 12, 13, 17: CT_CHAR
           ════════════════════════════════════════ */

        case 11: /* inside char literal — exactly one character */
            if (ch == '\'' || ch == '\0')
                err("line %d: empty or unterminated char literal", lineNumber);
            if(ch == '\\'){
                if(*(currChar + 1) == '\0')
                    err("line %d: unterminated char literal", lineNumber);
                pStartCh = currChar;
                currChar += 2; /* skip backslash and escaped char */
            } else{
                pStartCh = currChar;
                currChar++;
            }
            state = 12;
            break;

        case 12: /* expect closing quote */
            if (ch != '\'')
                err("line %d: expected closing ' in char literal", lineNumber);
            currChar++;
            state = 13;
            break;

        case 13: /* final: CT_CHAR */
            tk = addTk(CT_CHAR);
            state = 17;

        case 17:
            if (*pStartCh == '\\') {
                /* Translate the escape sequence */
                char escaped = *(pStartCh + 1);
                if      (escaped == 'n')  tk->i = '\n';
                else if (escaped == 't')  tk->i = '\t';
                else if (escaped == 'r')  tk->i = '\r';
                else if (escaped == '0')  tk->i = '\0';
                else if (escaped == '\\') tk->i = '\\';
                else if (escaped == '\'') tk->i = '\'';
                   else if (escaped == '\"') tk->i = '\"';
                else err("line %d: unknown escape sequence \\%c", lineNumber, escaped);
            } else {
                /* Normal character */
                tk->i = (unsigned char)*pStartCh;
            }
            return CT_CHAR;
        /* ════════════════════════════════════════
           STATES 14, 15, 16, 18: CT_STRING
           ════════════════════════════════════════ */

        case 14: /* consume string body */
            if      (ch == '"')  { currChar++; state = 16; }
            else if (ch == '\0') { err("line %d: unterminated string literal", lineNumber); }
            else if (ch == '\\') {
                /* escape the sequence at start of string */
                if (*(currChar + 1) == '\0')
                    err("line %d: unterminated escape sequence in string", lineNumber);
                currChar += 2; state = 15;
            } else{
                currChar++; 
                state = 15;
            }
            break;

        case 15: /* consume string body */
            if      (ch == '"')  { currChar++; state = 16; }
            else if (ch == '\0') { err("line %d: unterminated string literal", lineNumber); }
            else if (ch == '\\') {
                /* escape sequence in middle of string */
                if (*(currChar + 1) == '\0')
                    err("line %d: unterminated escape sequence in string", lineNumber);
                currChar += 2;
        
            } else {
                currChar++;
                state = 15; 
            }
            break;

        case 16: /* final: CT_STRING */
            tk = addTk(CT_STRING);
            state = 18;

        case 18:
            tk->text = createString(pStartCh, currChar - 1); /* exclude closing " */
            return CT_STRING;

        /* ════════════════════════════════════════
           STATES 19-20: identifier / keyword
           ════════════════════════════════════════ */

        case 19: /* identifier body */
            if (isalnum(ch) || ch == '_') { currChar++; }
            else                          { state = 20; }
            break;

        case 20: { /* final: keyword or ID */
            int len = (int)(currChar - pStartCh);
            if      (len==5 && !memcmp(pStartCh,"break" ,5)) tk = addTk(BREAK);
            else if (len==4 && !memcmp(pStartCh,"char"  ,4)) tk = addTk(CHAR);
            else if (len==6 && !memcmp(pStartCh,"double",6)) tk = addTk(DOUBLE);
            else if (len==4 && !memcmp(pStartCh,"else"  ,4)) tk = addTk(ELSE);
            else if (len==3 && !memcmp(pStartCh,"for"   ,3)) tk = addTk(FOR);
            else if (len==2 && !memcmp(pStartCh,"if"    ,2)) tk = addTk(IF);
            else if (len==3 && !memcmp(pStartCh,"int"   ,3)) tk = addTk(INT);
            else if (len==6 && !memcmp(pStartCh,"return",6)) tk = addTk(RETURN);
            else if (len==6 && !memcmp(pStartCh,"struct",6)) tk = addTk(STRUCT);
            else if (len==4 && !memcmp(pStartCh,"void"  ,4)) tk = addTk(VOID);
            else if (len==5 && !memcmp(pStartCh,"while" ,5)) tk = addTk(WHILE);
            else {
                tk = addTk(ID);
                tk->text = createString(pStartCh, currChar);
            }
            return tk->code;
        }

        } /* end switch */
    } /* end while */
}

/* ─────────────────────────────────────────────
   SHOW TOKENS
   ───────────────────────────────────────────── */
static const char *tkName[] = {
    "ID","CT_INT","CT_REAL","CT_CHAR","CT_STRING",
    "BREAK","CHAR","DOUBLE","ELSE","FOR","IF","INT",
    "RETURN","STRUCT","VOID","WHILE",
    "COMMA","SEMICOLON","LPAR","RPAR",
    "LBRACKET","RBRACKET","LACC","RACC","END",
    "ADD","SUB","MUL","DIV","DOT",
    "AND","OR","NOT",
    "ASSIGN","EQUAL","NOTEQ",
    "LESS","LESSEQ","GREATER","GREATEREQ"
};

void showTokens() {
    for (Token *tk = first; tk; tk = tk->next) {
        printf("%d:%s", tk->line, tkName[tk->code]);
        if (tk->code == ID || tk->code == CT_STRING)
            printf("(%s)", tk->text);
        else if (tk->code == CT_INT || tk->code == CT_CHAR)
            printf("(%ld)", tk->i);
        else if (tk->code == CT_REAL)
            printf("(%g)", tk->r);
        printf("\n");
    }
}

/* ─────────────────────────────────────────────
   FREE MEMORY
   ───────────────────────────────────────────── */
void freeTokens() {
    Token *tk = first;
    while (tk) {
        Token *next = tk->next;
        if (tk->code == ID || tk->code == CT_STRING)
            free(tk->text);
        free(tk);
        tk = next;
    }
    first = last = NULL;
}

/* ═══════════════════════════════════════════════════════════════════
   PARSER  —  Recursive Descent Parser for AtomC
   ═══════════════════════════════════════════════════════════════════
 
   HOW IT WORKS:
 
   The parser receives the linked list of tokens from the lexer and
   checks whether their order respects AtomC's grammar rules.
 
   Key concepts (Lab 4):
     crtTk        — pointer to the current token being examined
     consume(code) — if crtTk matches code, advance and return 1; else 0
     startTk      — saved at predicate entry so we can restore on failure
     Each grammar rule → one C function returning 1 (match) or 0 (no match)
 
   Left recursion elimination:
     Rules like  exprOr ::= exprOr OR exprAnd | exprAnd
     cannot be coded directly (infinite loop). We eliminate by turning
     the recursive tail into a while loop inside the same function.
   ═══════════════════════════════════════════════════════════════════ */
 
/* ── Parser globals ─────────────────────────────────────────────── */
Token *crtTk      = NULL;
Token *consumedTk = NULL;
 
/* consume: advance crtTk if it matches code, return 1; else return 0 */
int consume(TokenCode code) {
    if (crtTk->code == code) {
        consumedTk = crtTk;
        crtTk = crtTk->next;
        return 1;
    }
    return 0;
}
 
/* Forward declarations for mutually recursive predicates */
int stm();
int stmCompound();
int expr();
int exprUnary();
 
/* ─── arrayDecl: LBRACKET CT_INT? RBRACKET ──────────────────────────
   Optional array size declaration: [] or [10].
   CT_INT? means the size number is optional.                          */
int arrayDecl() {
    Token *startTk = crtTk;
    if (consume(LBRACKET)) {
        consume(CT_INT);           /* optional array size              */
        if (!consume(RBRACKET))
            tkerr(crtTk, "missing ] in array declaration");
        return 1;
    }
    crtTk = startTk;
    return 0;
}
 
/* ─── typeBase: INT | DOUBLE | CHAR | STRUCT ID ─────────────────────
   Base type keywords. STRUCT must be followed by an identifier.       */
int typeBase() {
    if (consume(INT))    return 1;
    if (consume(DOUBLE)) return 1;
    if (consume(CHAR))   return 1;
    if (consume(STRUCT)) {
        if (!consume(ID))
            tkerr(crtTk, "expected struct name after 'struct'");
        return 1;
    }
    return 0;
}
 
/* ─── varDef: typeBase ID arrayDecl? SEMICOLON ──────────────────────
   Variable definition. Examples: int x;  double arr[10];             */
int varDef() {
    Token *startTk = crtTk;
    if (typeBase()) {
        if (consume(ID)) {
            arrayDecl();  /* optional array brackets          */        
            if(!consume(SEMICOLON))
                //varDef is last checked, so if it's not respecting the format, direct error 
                tkerr(crtTk, "missing ; after variable declaration");
            return 1;
        }
        crtTk = startTk;
    } 
    return 0;
}
 
/* ─── fnParam: typeBase ID arrayDecl? ───────────────────────────────
   One function parameter. Example: int x,  double arr[]              */
int fnParam() {
    Token *startTk = crtTk;
    if (typeBase()) {
        if (consume(ID)) {
            arrayDecl();
            return 1;
        }
        crtTk = startTk;
    }
    return 0;
}
 
/* ─── exprPrimary ────────────────────────────────────────────────
   exprPrimary: ID ( LPAR ( expr ( COMMA expr )* )? RPAR )?
              | CT_INT | CT_REAL | CT_CHAR | CT_STRING
              | LPAR expr RPAR
   Atoms: literals, identifiers, function calls, parenthesized exprs. */
int exprPrimary() {
    Token *startTk = crtTk;
    if (consume(ID)) {
        if (consume(LPAR)) {
            /* function call — optional argument list */
            if (expr()) {
                while (consume(COMMA)) {
                    if (!expr())
                        tkerr(crtTk, "expected expression after ,");
                }
            }
            if (!consume(RPAR))
                tkerr(crtTk, "missing ) in function call");
        }
        return 1;
    }
    if (consume(CT_INT))    return 1;
    if (consume(CT_REAL))   return 1;
    if (consume(CT_CHAR))   return 1;
    if (consume(CT_STRING)) return 1;
    if (consume(LPAR)) {
        if (!expr())
            tkerr(crtTk, "expected expression after (");
        if (!consume(RPAR))
            tkerr(crtTk, "missing ) after expression");
        return 1;
    }
    crtTk = startTk;
    return 0;
}
 
/* ─── exprPostfix ────────────────────────────────────────────────────
   Original (left-recursive):
     exprPostfix ::= exprPostfix LBRACKET expr RBRACKET
                   | exprPostfix DOT ID
                   | exprPrimary
   LEFT RECURSION ELIMINATED:
     Match one exprPrimary, then loop consuming postfix ops.            */
int exprPostfix() {
    Token *startTk = crtTk;
    if (!exprPrimary()) { crtTk = startTk; return 0; }
    while (1) {
        if (consume(LBRACKET)) {
            if (!expr())     tkerr(crtTk, "expected expression inside []");
            if (!consume(RBRACKET)) tkerr(crtTk, "missing ]");
        } else if (consume(DOT)) {
            if (!consume(ID)) tkerr(crtTk, "expected field name after .");
        } else break;
    }
    return 1;
}
 
/* ─── exprUnary: ( SUB | NOT ) exprUnary | exprPostfix ──────────────
   Right-recursive (no transformation needed). Try prefix op first,
   then fall through to postfix.                                        */
int exprUnary() {
    Token *startTk = crtTk;
    if (consume(SUB) || consume(NOT)) {
        if (!exprUnary())
            tkerr(crtTk, "expected expression after unary operator");
        return 1;
    }
    if (exprPostfix()) return 1;
    crtTk = startTk;
    return 0;
}
 
/* ─── exprCast: LPAR typeBase arrayDecl? RPAR exprCast | exprUnary ──
   C-style cast. Try cast form first; if LPAR not followed by a type,
   restore and fall through to unary.                                   */
int exprCast() {
    Token *startTk = crtTk;
    if (consume(LPAR)) {
        if (typeBase()) {
            arrayDecl();
            if (!consume(RPAR)) tkerr(crtTk, "missing ) after cast type");
            if (!exprCast())    tkerr(crtTk, "expected expression after cast");
            return 1;
        }
        crtTk = startTk;
    }
    if (exprUnary()) return 1;
    crtTk = startTk;
    return 0;
}
 
/* ─── exprMul (left recursion → loop) ───────────────────────────────
   exprMul ::= exprMul ( MUL | DIV ) exprCast | exprCast             */
int exprMul() {
    Token *startTk = crtTk;
    if (!exprCast()) { crtTk = startTk; return 0; }
    while (consume(MUL) || consume(DIV)) {
        if (!exprCast()) tkerr(crtTk, "expected expression after * or /");
    }
    return 1;
}
 
/* ─── exprAdd (left recursion → loop) ───────────────────────────────
   exprAdd ::= exprAdd ( ADD | SUB ) exprMul | exprMul               */
int exprAdd() {
    Token *startTk = crtTk;
    if (!exprMul()) { crtTk = startTk; return 0; }
    while (consume(ADD) || consume(SUB)) {
        if (!exprMul()) tkerr(crtTk, "expected expression after + or -");
    }
    return 1;
}
 
/* ─── exprRel (left recursion → loop) ───────────────────────────────
   exprRel ::= exprRel ( LESS|LESSEQ|GREATER|GREATEREQ ) exprAdd | exprAdd */
int exprRel() {
    Token *startTk = crtTk;
    if (!exprAdd()) { crtTk = startTk; return 0; }
    while (consume(LESS)||consume(LESSEQ)||consume(GREATER)||consume(GREATEREQ)) {
        if (!exprAdd()) tkerr(crtTk, "expected expression after relational operator");
    }
    return 1;
}
 
/* ─── exprEq (left recursion → loop) ────────────────────────────────
   exprEq ::= exprEq ( EQUAL | NOTEQ ) exprRel | exprRel             */
int exprEq() {
    Token *startTk = crtTk;
    if (!exprRel()) { crtTk = startTk; return 0; }
    while (consume(EQUAL) || consume(NOTEQ)) {
        if (!exprRel()) tkerr(crtTk, "expected expression after == or !=");
    }
    return 1;
}
 
/* ─── exprAnd (left recursion → loop) ───────────────────────────────
   exprAnd ::= exprAnd AND exprEq | exprEq                            */
int exprAnd() {
    Token *startTk = crtTk;
    if (!exprEq()) { crtTk = startTk; return 0; }
    while (consume(AND)) {
        if (!exprEq()) tkerr(crtTk, "expected expression after &&");
    }
    return 1;
}
 
/* ─── exprOr (left recursion → loop) ────────────────────────────────
   exprOr ::= exprOr OR exprAnd | exprAnd                             */
int exprOr() {
    Token *startTk = crtTk;
    if (!exprAnd()) { crtTk = startTk; return 0; }
    while (consume(OR)) {
        if (!exprAnd()) tkerr(crtTk, "expected expression after ||");
    }
    return 1;
}
 
/* ─── exprAssign ─────────────────────────────────────────────────────
   exprAssign: exprUnary ASSIGN exprAssign | exprOr
   Right-associative. We try the assignment form first; if the unary
   part is not followed by ASSIGN we restore and try exprOr.           */
int exprAssign() {
    Token *startTk = crtTk;
    if (exprUnary()) {
        if (consume(ASSIGN)) {
            if (!exprAssign())
                tkerr(crtTk, "expected expression after =");
            return 1;
        }
        crtTk = startTk;          /* had unary but no ASSIGN — restore  */
    }
    if (exprOr()) return 1;
    crtTk = startTk;
    return 0;
}
 
/* ─── expr: exprAssign ───────────────────────────────────────────────
   Top-level expression rule, delegates down the precedence chain.     */
int expr() {
    return exprAssign();
}
 
/* ─── stmCompound: LACC ( varDef | stm )* RACC ─────────────────────
   A brace-delimited block. Contains any mix of variable definitions
   and statements, zero or more times.                                  */
int stmCompound() {
    Token *startTk = crtTk;
    if (!consume(LACC)) { crtTk = startTk; return 0; }
    while (1) {
        if (varDef())      { /* continue */ }
        else if (stm())    { /* continue */ }
        else break;
    }
    if (!consume(RACC))
        tkerr(crtTk, "missing } or invalid statement inside block");
    return 1;
}
 
/* ─── stm ────────────────────────────────────────────────────────────
   stm: stmCompound
      | IF LPAR expr RPAR stm ( ELSE stm )?
      | WHILE LPAR expr RPAR stm
      | FOR LPAR expr? SEMICOLON expr? SEMICOLON expr? RPAR stm
      | BREAK SEMICOLON
      | RETURN expr? SEMICOLON
      | expr? SEMICOLON
   Each alternative tried in order.                                     */
int stm() {
    Token *startTk = crtTk;
 
    if (stmCompound()) return 1;
 
    if (consume(IF)) {
        if (!consume(LPAR)) tkerr(crtTk, "missing ( after if");
        if (!expr())        tkerr(crtTk, "missing or invalid condition after if (");
        if (!consume(RPAR)) tkerr(crtTk, "missing ) after if condition");
        if (!stm())         tkerr(crtTk, "missing statement after if");
        if (consume(ELSE)) {
            if (!stm())     tkerr(crtTk, "missing statement after else");
        }
        return 1;
    }
 
    if (consume(WHILE)) {
        if (!consume(LPAR)) tkerr(crtTk, "missing ( after while");
        if (!expr())        tkerr(crtTk, "missing or invalid condition after while (");
        if (!consume(RPAR)) tkerr(crtTk, "missing ) after while condition");
        if (!stm())         tkerr(crtTk, "missing statement after while");
        return 1;
    }
 
    if (consume(FOR)) {
        if (!consume(LPAR)) tkerr(crtTk, "missing ( after for");
        expr();                        /* init — optional              */
        if (!consume(SEMICOLON)) tkerr(crtTk, "missing ; in for");
        expr();                        /* condition — optional         */
        if (!consume(SEMICOLON)) tkerr(crtTk, "missing ; in for");
        expr();                        /* increment — optional         */
        if (!consume(RPAR)) tkerr(crtTk, "missing ) after for");
        if (!stm())         tkerr(crtTk, "missing statement after for");
        return 1;
    }
 
    if (consume(BREAK)) {
        if (!consume(SEMICOLON)) tkerr(crtTk, "missing ; after break");
        return 1;
    }
 
    if (consume(RETURN)) {
        expr();                        /* return value — optional      */
        if (!consume(SEMICOLON)) tkerr(crtTk, "missing ; after return");
        return 1;
    }
 
    /* expression statement or empty statement */
    expr();
    if (consume(SEMICOLON)) return 1;
 
    crtTk = startTk;
    return 0;
}
 
/* ─── structDef: STRUCT ID LACC varDef* RACC SEMICOLON ──────────────
   Struct definition with zero or more member variable definitions.    */
int structDef() {
    Token* startTk = crtTk;
    if (!consume(STRUCT)) return 0;
    if (!consume(ID))
        tkerr(crtTk, "expected struct name after 'struct'");
    if (!consume(LACC)){
        crtTk = startTk;
        return 0; /* not a struct def — could be varDef with type 'struct' */
    }
    while (varDef()) {}
    if (!consume(RACC))
        tkerr(crtTk, "missing } in struct definition");
    if (!consume(SEMICOLON))
        tkerr(crtTk, "missing ; after struct definition");
    return 1;
}
 
/* ─── fnDef ──────────────────────────────────────────────────────────
   fnDef: ( typeBase | VOID ) ID LPAR ( fnParam ( COMMA fnParam )* )? RPAR stmCompound
   Function definition. We try typeBase first; if not found, try VOID.
   After the name we MUST see '(' — if not, this might be a varDef, so
   we restore crtTk and return 0.                                       */
int fnDef() {
    Token *startTk = crtTk;
    if (!typeBase()) {
        if (!consume(VOID)) { crtTk = startTk; return 0; }
    }
    if (!consume(ID))   { crtTk = startTk; return 0; }
    if (!consume(LPAR)) { crtTk = startTk; return 0; }
    if (fnParam()) {
        while (consume(COMMA)) {
            if (!fnParam()) tkerr(crtTk, "expected parameter after ,");
        }
    }
    if (!consume(RPAR))    tkerr(crtTk, "missing ) after parameters");
    if (!stmCompound())    tkerr(crtTk, "missing function body {}");
    return 1;
}
 
/* ─── unit: ( structDef | fnDef | varDef )* END ─────────────────────
   The entire program. We try structDef first (starts with STRUCT, so
   unambiguous), then fnDef (type + name + LPAR), then varDef
   (type + name + no LPAR). The loop exits when none match.            */
int unit() {
    while (1) {
        if      (structDef()) {}
        else if (fnDef())     {}
        else if (varDef())    {}
        else break;
    }
    if (!consume(END))
        tkerr(crtTk, "unexpected token at top level");
    return 1;
}
 
/* ─────────────────────────────────────────────
   MAIN
   ───────────────────────────────────────────── */
int main(int argc, char **argv) {
    if (argc < 2) {
        fprintf(stderr, "usage: %s <source_file>\n", argv[0]);
        return 1;
    }
 
    FILE *f = fopen(argv[1], "rb");
    if (!f) { fprintf(stderr, "cannot open file: %s\n", argv[1]); return 1; }
 
    fseek(f, 0, SEEK_END);
    long fsize = ftell(f);
    rewind(f);
 
    char *buf = (char*)malloc(fsize + 1);
    if (!buf) err("not enough memory");
    fread(buf, 1, fsize, f);
    buf[fsize] = '\0';
    fclose(f);
 
    /* Phase 1: Lexical analysis */
    currChar = buf;
    while (getNextToken() != END) {}
 
    /* Phase 2: Syntactic analysis */
    crtTk = first;
    unit();
 
    printf("Syntactic analysis: OK\n");
 
    showTokens();
    freeTokens();
    free(buf);
    return 0;
}