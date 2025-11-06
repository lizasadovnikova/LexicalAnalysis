#include <iostream>
#include <string>
#include <unordered_set>
#include <cctype>
#include <vector>
#include <cstring>
#include <fstream>
#include <sstream>
#include <regex>


using namespace std;

struct Frag {
    string lex;
    size_t line;
    size_t col;
};

static const string kTwoCharOps[] = {
    "<=", ">=", "<>", "+=", "-=", "*=", "/=", "\\=", "^=", "&="
};
static const string kOneCharOps = "+-*/\\^=<>&";
static const string kDelims = "(),.:[];";

static bool isBoundary(char c) {
    return std::isspace((unsigned char)c) ||
        kOneCharOps.find(c) != string::npos ||
        kDelims.find(c) != string::npos ||
        c == '\'' || c == '"';
}


enum class TokenType {
    NUMBER_DEC, NUMBER_FLOAT, NUMBER_HEX, NUMBER_OCT,
    STRING, CHAR,
    PREPROCESSOR,
    COMMENT,
    KEYWORD,
    OPERATOR,
    DELIM,
    IDENT,
    ERROR,
    END_OF_FILE
};

struct Token {
    TokenType type;
    string lexeme;
    size_t line, col;
};

static const unordered_set<string> kKeywords = {
    // control
    "IF","THEN","ELSE","ELSEIF","END","ENDIF","SELECT","CASE","FOR","TO","NEXT",
    "STEP","WHILE","WEND","DO","LOOP","UNTIL","EXIT","TRY","CATCH","FINALLY",
    "THROW","WITH","GOTO","RETURN","CONTINUE",
    // decl/OOP/access
    "DIM","AS","REDIM","PRESERVE","CONST","STATIC","NEW",
    "CLASS","MODULE","STRUCTURE","INTERFACE","ENUM","OF",
    "INHERITS","IMPLEMENTS","OVERRIDES","OVERLOADS","MUSTOVERRIDE",
    "NOTINHERITABLE","NOTOVERRIDABLE","READONLY","WRITEONLY","PROPERTY",
    "GET","SET","SUB","FUNCTION","BYVAL","BYREF","OPTIONAL","PARAMARRAY",
    "PUBLIC","PRIVATE","PROTECTED","FRIEND","SHADOWS","PARTIAL",
    // literals/refs
    "NOTHING","TRUE","FALSE","ME","MYBASE","MYCLASS",
    // namespaces/import
    "IMPORTS","NAMESPACE",
    // LINQ (subset)
    "FROM","WHERE","SELECT","GROUP","BY","ORDER","ASCENDING","DESCENDING","LET","IN","JOIN","ON","EQUALS","INTO",

    // VB TYPE KEYWORDS
    "BOOLEAN","BYTE","SBYTE","SHORT","USHORT","INTEGER","UINTEGER","LONG","ULONG",
    "SINGLE","DOUBLE","DECIMAL","STRING","CHAR","OBJECT","DATE"
};


static const unordered_set<string> kWordOperators = {
    "AND","OR","NOT","XOR","MOD","ANDALSO","ORELSE","IS","LIKE"
};

static bool isIdentStart(char c) { return std::isalpha((unsigned char)c) || c == '_'; }
static bool isIdentPart(char c) { return std::isalnum((unsigned char)c) || c == '_'; }
static bool isHex(char c) {
    return (c >= '0' && c <= '9') || (c >= 'A' && c <= 'F') || (c >= 'a' && c <= 'f');
}
static bool isOct(char c) { return c >= '0' && c <= '7'; }
static string upper(string s) { for (char& c : s) c = (char)std::toupper((unsigned char)c); return s; }

vector<Frag> splitLexemes(const string& src) {
    vector<Frag> out;
    size_t i = 0, line = 1, col = 1;

    auto push = [&](const string& s, size_t l, size_t c) {
        if (!s.empty()) out.push_back({ s, l, c });
        };

    auto adv = [&](char c) {
        if (c == '\n') { line++; col = 1; }
        else col++;
        i++;
        };

    while (i < src.size()) {
        char c = src[i];

        if (std::isspace((unsigned char)c)) { adv(c); continue; }

        if (c == '\'') {
            size_t sl = line, sc = col;
            string lex;
            while (i < src.size() && src[i] != '\n') { lex.push_back(src[i]); adv(src[i]); }
            push(lex, sl, sc);
            continue;
        }

        if (c == '"') {
            size_t sl = line, sc = col;
            string lex; lex.push_back(c); adv(c);
            bool closed = false;
            while (i < src.size()) {
                char d = src[i]; lex.push_back(d); adv(d);
                if (d == '"') {
                    if (i < src.size() && src[i] == '"') { lex.push_back(src[i]); adv(src[i]); }
                    else { closed = true; break; }
                }
                if (d == '\n') break; // незакритий р€док
            }
            push(lex, sl, sc);
            continue;
        }

        if (c == '#') {
            size_t sl = line, sc = col;
            string lex;
            while (i < src.size() && src[i] != '\n') { lex.push_back(src[i]); adv(src[i]); }
            push(lex, sl, sc);
            continue;
        }

        if (c == '&' && i + 1 < src.size() && (src[i + 1] == 'H' || src[i + 1] == 'h' || src[i + 1] == 'O' || src[i + 1] == 'o')) {
            size_t sl = line, sc = col;
            string lex;
            lex.push_back(src[i]); adv(src[i]);        // &
            lex.push_back(src[i]); adv(src[i]);        // H/h/O/o

            if (lex[1] == 'H' || lex[1] == 'h') {
                while (i < src.size() && isHex(src[i])) { lex.push_back(src[i]); adv(src[i]); }
            }
            else {
                while (i < src.size() && isOct(src[i])) { lex.push_back(src[i]); adv(src[i]); }
            }

            while (i < src.size() && std::strchr("%&@!#$", src[i])) { lex.push_back(src[i]); adv(src[i]); }

            while (i < src.size() && !isBoundary(src[i])) { lex.push_back(src[i]); adv(src[i]); }

            push(lex, sl, sc);
            continue;
        }

        if (std::isdigit((unsigned char)c)) {
            size_t sl = line, sc = col;
            string lex;

            while (i < src.size() && std::isdigit((unsigned char)src[i])) { lex.push_back(src[i]); adv(src[i]); }

            if (i + 1 < src.size() && src[i] == '.' && std::isdigit((unsigned char)src[i + 1])) {
                lex.push_back(src[i]); adv(src[i]);
                while (i < src.size() && std::isdigit((unsigned char)src[i])) { lex.push_back(src[i]); adv(src[i]); }
            }

            if (i < src.size() && (src[i] == 'E' || src[i] == 'e' || src[i] == 'D' || src[i] == 'd')) {
                lex.push_back(src[i]); adv(src[i]);
                if (i < src.size() && (src[i] == '+' || src[i] == '-')) { lex.push_back(src[i]); adv(src[i]); }
                while (i < src.size() && std::isdigit((unsigned char)src[i])) { lex.push_back(src[i]); adv(src[i]); }
            }

            while (i < src.size() && std::strchr("%&@!#$", src[i])) { lex.push_back(src[i]); adv(src[i]); }

            push(lex, sl, sc);
            continue;
        }

        if (std::isalpha((unsigned char)c) || c == '_') {
            size_t sl = line, sc = col;
            string lex;
            while (i < src.size() && (std::isalnum((unsigned char)src[i]) || src[i] == '_')) { lex.push_back(src[i]); adv(src[i]); }
            if (i < src.size() && std::strchr("%&@!#$", src[i])) { lex.push_back(src[i]); adv(src[i]); }
            push(lex, sl, sc);
            continue;
        }

        bool matchedTwo = false;
        for (auto& op : kTwoCharOps) {
            if (i + 1 < src.size() && src[i] == op[0] && src[i + 1] == op[1]) {
                push(op, line, col);
                adv(src[i]); adv(src[i]);
                matchedTwo = true; break;
            }
        }
        if (matchedTwo) continue;

        if (kOneCharOps.find(c) != string::npos || kDelims.find(c) != string::npos) {
            push(string(1, c), line, col);
            adv(c);
            continue;
        }

        {
            size_t sl = line, sc = col;
            string lex;
            while (i < src.size() && !isBoundary(src[i])) { lex.push_back(src[i]); adv(src[i]); }
            push(lex, sl, sc);
            continue;
        }
    }

    return out;
}


// ANSI colors
static const string RESET = "\x1b[0m";
static const string BOLD = "\x1b[1m";
static string colorFor(TokenType t) {
    switch (t) {
    case TokenType::KEYWORD:        return "\x1b[94m";            // bright blue
    case TokenType::IDENT:          return "\x1b[0m";             // default
    case TokenType::NUMBER_DEC:
    case TokenType::NUMBER_FLOAT:
    case TokenType::NUMBER_HEX:
    case TokenType::NUMBER_OCT:     return "\x1b[36m";            // cyan
    case TokenType::STRING:
    case TokenType::CHAR:           return "\x1b[92m";            // green
    case TokenType::COMMENT:        return "\x1b[90m";            // gray
    case TokenType::OPERATOR:       return "\x1b[33m";            // yellow
    case TokenType::DELIM:          return "\x1b[95m";            // magenta
    case TokenType::PREPROCESSOR:   return "\x1b[95m" + BOLD;     // bold magenta
    case TokenType::ERROR:          return "\x1b[97m\x1b[41m";    // white on red
    default:                        return "\x1b[0m";
    }
}

struct Lexer {
    const string src;
    size_t i = 0, line = 1, col = 1;

    Lexer(string s) :src(std::move(s)) {}
    bool eof() const { return i >= src.size(); }
    char peek(int off = 0) const { return (i + off < src.size()) ? src[i + off] : '\0'; }
    char get() {
        if (eof()) return '\0';
        char c = src[i++];
        if (c == '\n') { line++; col = 1; }
        else col++;
        return c;
    }

    void skipSpaces() {
        while (!eof()) {
            char c = peek();
            if (c == ' ' || c == '\t' || c == '\r') { get(); }
            else break;
        }
    }

    bool atLineStart() {
        if (i == 0) return true;
        size_t j = i;
        while (j > 0 && src[j - 1] != '\n') j--;
        for (size_t k = j;k < i;k++) {
            char c = src[k];
            if (!(c == ' ' || c == '\t' || c == '\r')) return false;
        }
        return true;
    }

    Token make(TokenType t, const string& lex, size_t l, size_t c) {
        return Token{ t, lex, l, c };
    }

    Token readLineComment(size_t startLine, size_t startCol, const string& lead) {
        string lex = lead;
        while (!eof() && peek() != '\n')
            lex.push_back(get());
        return make(TokenType::COMMENT, lex, startLine, startCol);
    }

    Token readString(size_t startLine, size_t startCol) {
        string raw;
        raw.push_back(get()); // opening "
        bool closed = false;
        while (!eof()) {
            char c = get();
            raw.push_back(c);
            if (c == '"') {
                if (peek() == '"') { // escaped ""
                    raw.push_back(get());
                }
                else {
                    closed = true; break;
                }
            }
            else if (c == '\n' || c == '\0') {
                break;
            }
        }
        if (!closed) {
            return make(TokenType::ERROR, "Unterminated string literal", startLine, startCol);
        }
        string unescaped;
        for (size_t k = 1;k + 1 < raw.size();) {
            if (raw[k] == '"' && raw[k + 1] == '"') { unescaped.push_back('"'); k += 2; }
            else { unescaped.push_back(raw[k]); k++; }
        }
        TokenType tt = (unescaped.size() == 1 ? TokenType::CHAR : TokenType::STRING);
        return make(tt, raw, startLine, startCol);
    }

    Token readNumber(size_t startLine, size_t startCol) {
        string lex;

        if (peek() == '&' && (peek(1) == 'H' || peek(1) == 'h' || peek(1) == 'O' || peek(1) == 'o')) {
            lex.push_back(get()); // &
            char k = get();       // H/h/O/o
            lex.push_back(k);

            if (k == 'H' || k == 'h') {
                if (!isHex(peek()))
                    return make(TokenType::ERROR, "Expected hex digits after &H", startLine, startCol);

                while (isHex(peek())) lex.push_back(get());

                if (!isspace(peek()) && peek() != '\0' && !strchr("%&@!#$", peek()) &&
                    !isHex(peek())) {
                    return make(TokenType::ERROR, "Invalid hex digit after &H", startLine, startCol);
                }

                while (strchr("%&@!#$", peek())) lex.push_back(get());
                return make(TokenType::NUMBER_HEX, lex, startLine, startCol);
            }
            else { // &O Ч octal
                if (!isOct(peek()))
                    return make(TokenType::ERROR, "Expected oct digits after &O", startLine, startCol);

                while (isOct(peek())) lex.push_back(get());

                if (!isspace(peek()) && peek() != '\0' && !strchr("%&@!#$", peek()) &&
                    !isOct(peek())) {
                    return make(TokenType::ERROR, "Invalid oct digit after &O", startLine, startCol);
                }

                while (strchr("%&@!#$", peek())) lex.push_back(get());
                return make(TokenType::NUMBER_OCT, lex, startLine, startCol);
            }
        }

        bool hasDot = false, hasExp = false;
        while (isdigit((unsigned char)peek())) lex.push_back(get());

        if (peek() == '.' && isdigit((unsigned char)peek(1))) {
            hasDot = true;
            lex.push_back(get());
            while (isdigit((unsigned char)peek())) lex.push_back(get());
        }

        if ((peek() == 'E' || peek() == 'e' || peek() == 'D' || peek() == 'd')) {
            hasExp = true;
            lex.push_back(get());
            if (peek() == '+' || peek() == '-') lex.push_back(get());
            if (!isdigit((unsigned char)peek()))
                return make(TokenType::ERROR, "Malformed exponent", startLine, startCol);
            while (isdigit((unsigned char)peek())) lex.push_back(get());
        }

        while (strchr("%&@!#$", peek())) lex.push_back(get());
        return make(hasDot || hasExp ? TokenType::NUMBER_FLOAT : TokenType::NUMBER_DEC, lex, startLine, startCol);
    }


    Token readWordOrComment(size_t startLine, size_t startCol) {
        string lex;
        while (isIdentPart(peek())) lex.push_back(get());
        string U = upper(lex);
        if (U == "REM") {
            string lead = lex;
            while (!eof() && peek() != '\n') lead.push_back(get());
            return make(TokenType::COMMENT, lead, startLine, startCol);
        }
        if (kKeywords.count(U)) return make(TokenType::KEYWORD, lex, startLine, startCol);
        if (kWordOperators.count(U)) return make(TokenType::OPERATOR, lex, startLine, startCol);

        if (strchr("%&@!#$", peek())) {
            char t = get();
            lex.push_back(t);
        }
        return make(TokenType::IDENT, lex, startLine, startCol);
    }

    Token readPreprocessor(size_t startLine, size_t startCol) {
        string lex;
        lex.push_back(get()); // '#'
        while (!eof() && peek() != '\n') lex.push_back(get());
        return make(TokenType::PREPROCESSOR, lex, startLine, startCol);
    }

    Token readPunct(size_t startLine, size_t startCol) {
        char c = get();
        string lex(1, c);
        char n = peek();

        auto two = [&](char a, char b) {
            if (c == a && n == b) { lex.push_back(get()); return true; }
            return false;
            };

        if (two('<', '>') || two('<', '=') || two('>', '=')
            || two('+', '=') || two('-', '=')
            || two('*', '=') || two('/', '=')
            || two('\\', '=') || two('^', '=')
            || two('&', '=')) {
            return make(TokenType::OPERATOR, lex, startLine, startCol);
        }

        if (string("+-*/\\^=<>&,.:()[]").find(c) != string::npos) {
            TokenType t = (string("(),.:[]").find(c) != string::npos) ? TokenType::DELIM : TokenType::OPERATOR;
            return make(t, lex, startLine, startCol);
        }
        if (c == ';') return make(TokenType::DELIM, lex, startLine, startCol);

        return make(TokenType::ERROR, string("Unrecognized symbol: ") + lex, startLine, startCol);
    }

    Token next() {
        if (eof()) return make(TokenType::END_OF_FILE, "", line, col);

        if (atLineStart() && peek() == '#') {
            size_t sl = line, sc = col;
            return readPreprocessor(sl, sc);
        }

        skipSpaces();
        if (eof()) return make(TokenType::END_OF_FILE, "", line, col);

        size_t sl = line, sc = col;
        char c = peek();

        if (c == '\n') { get(); return next(); }

        if (c == '\'') {
            return readLineComment(sl, sc, string(1, get()));
        }

        if (c == '"') {
            return readString(sl, sc);
        }

        if (isdigit((unsigned char)c) || (c == '&' && (peek(1) == 'H' || peek(1) == 'h' || peek(1) == 'O' || peek(1) == 'o'))) {
            return readNumber(sl, sc);
        }

        if (isIdentStart(c)) {
            return readWordOrComment(sl, sc);
        }

        return readPunct(sl, sc);
    }
};

Token classify(const Frag& f) {
    const string& s = f.lex;
    string U = upper(s);

    if (!s.empty() && s[0] == '\'') {
        return { TokenType::COMMENT, s, f.line, f.col };
    }

    if (!s.empty() && s[0] == '#') {
        return { TokenType::PREPROCESSOR, s, f.line, f.col };
    }

    if (s.size() >= 2 && s[0] == '&' && (s[1] == 'H' || s[1] == 'h')) {
        static const regex reHex(R"(^&[Hh][0-9A-Fa-f]+[%&@!#$]?$)");
        if (!regex_match(s, reHex))
            return { TokenType::ERROR, "Invalid hex literal", f.line, f.col };
    }
    if (s.size() >= 2 && s[0] == '&' && (s[1] == 'O' || s[1] == 'o')) {
        static const regex reOct(R"(^&[Oo][0-7]+[%&@!#$]?$)");
        if (!regex_match(s, reOct))
            return { TokenType::ERROR, "Invalid octal literal", f.line, f.col };
    }

    if (s.size() >= 2 && s.front() == '"') {
        if (s.back() == '"') {

            size_t innerLen = s.size() - 2;
            TokenType tt = (innerLen == 1 ? TokenType::CHAR : TokenType::STRING);
            return { tt, s, f.line, f.col };
        }
        else {
            return { TokenType::ERROR, "Unterminated string literal", f.line, f.col };
        }
    }

    for (auto& op : kTwoCharOps) if (s == op) return { TokenType::OPERATOR, s, f.line,f.col };
    if (s.size() == 1) {
        if (kOneCharOps.find(s[0]) != string::npos)  return { TokenType::OPERATOR, s, f.line,f.col };
        if (kDelims.find(s[0]) != string::npos)   return { TokenType::DELIM,    s, f.line,f.col };
    }

    static const regex reHex(R"(^&[Hh][0-9A-Fa-f]+[%&@!#$]?$)");
    static const regex reOct(R"(^&[Oo][0-7]+[%&@!#$]?$)");
    static const regex reFloat(R"(^\d+\.\d+([EeDd][+-]?\d+)?[%&@!#$]?$)");
    static const regex reExp(R"(^\d+([EeDd][+-]?\d+)[%&@!#$]?$)");
    static const regex reDec(R"(^\d+[%&@!#$]?$)");

    if (regex_match(s, reHex))   return { TokenType::NUMBER_HEX,   s, f.line, f.col };
    if (regex_match(s, reOct))   return { TokenType::NUMBER_OCT,   s, f.line, f.col };
    if (regex_match(s, reFloat)) return { TokenType::NUMBER_FLOAT, s, f.line, f.col };
    if (regex_match(s, reExp))   return { TokenType::NUMBER_FLOAT, s, f.line, f.col };
    if (regex_match(s, reDec))   return { TokenType::NUMBER_DEC,   s, f.line, f.col };

    if (kWordOperators.count(U)) return { TokenType::OPERATOR, s, f.line, f.col };

    if (kKeywords.count(U))      return { TokenType::KEYWORD,  s, f.line, f.col };

    static const regex reIdent(R"(^[A-Za-z_][A-Za-z0-9_]*[%&@!#$]?$)");
    if (regex_match(s, reIdent)) return { TokenType::IDENT, s, f.line, f.col };

    return { TokenType::ERROR, string("Unrecognized symbol: ") + s, f.line, f.col };
}

static string tokenName(TokenType t) {
    switch (t) {
    case TokenType::NUMBER_DEC:   return "NUMBER_DEC";
    case TokenType::NUMBER_FLOAT: return "NUMBER_FLOAT";
    case TokenType::NUMBER_HEX:   return "NUMBER_HEX";
    case TokenType::NUMBER_OCT:   return "NUMBER_OCT";
    case TokenType::STRING:       return "STRING";
    case TokenType::CHAR:         return "CHAR";
    case TokenType::PREPROCESSOR: return "PREPROCESSOR";
    case TokenType::COMMENT:      return "COMMENT";
    case TokenType::KEYWORD:      return "KEYWORD";
    case TokenType::OPERATOR:     return "OPERATOR";
    case TokenType::DELIM:        return "DELIM";
    case TokenType::IDENT:        return "IDENT";
    case TokenType::ERROR:        return "ERROR";
    case TokenType::END_OF_FILE:  return "EOF";
    }
    return "?";
}

int main() {
    // читаЇмо файл sample.vb
    ifstream in("C:\\LabWorks\\lab3year\\LexicalAnalysis\\sample.vb");


    if (!in) {
        cerr << "File not found\n";
        return 1;
    }

    ostringstream oss;
    oss << in.rdbuf();
    string code = oss.str();

    auto frags = splitLexemes(code);
    for (auto& f : frags) {
        Token t = classify(f);
        cout << colorFor(t.type)
            << t.lexeme
            << RESET
            << "  <" << tokenName(t.type) << ">  @" << t.line << ":" << t.col
            << "\n";
    }

    return 0;
}
