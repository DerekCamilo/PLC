package plc.project.parser;

import com.google.common.base.Preconditions;
import plc.project.lexer.Token;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

/**
 * This style of parser is called <em>recursive descent</em>. Each rule in our
 * grammar has dedicated function, and references to other rules correspond to
 * calling that function. Recursive rules are therefore supported by actual
 * recursive calls, while operator precedence is encoded via the grammar.
 *
 * <p>The parser has a similar architecture to the lexer, just with
 * {@link Token}s instead of characters. As before, {@link TokenStream#peek} and
 * {@link TokenStream#match} help with traversing the token stream. Instead of
 * emitting tokens, you will instead need to extract the literal value via
 * {@link TokenStream#get} to be added to the relevant AST.
 */
public final class Parser {

    private final TokenStream tokens;

    public Parser(List<Token> tokens) {
        this.tokens = new TokenStream(tokens);
    }

    public Ast parse(String rule) throws ParseException {
        var ast = switch (rule) {
            case "source" -> parseSource();
            case "stmt" -> parseStmt();
            case "expr" -> parseExpr();
            default -> throw new AssertionError(rule);
        };
        if (tokens.has(0)) {
            throw new ParseException("Expected end of input.", tokens.getNext());
        }
        return ast;
    }

    private Ast.Source parseSource() throws ParseException {
        var statements = new ArrayList<Ast.Stmt>();
        while (tokens.has(0)) {
            statements.add(parseStmt());
        }
        return new Ast.Source(statements);
    }

    private Ast.Stmt parseStmt() throws ParseException {
        if (tokens.peek("LET")) return parseLetStmt();
        if (tokens.peek("DEF")) return parseDefStmt();
        if (tokens.peek("IF")) return parseIfStmt();
        if (tokens.peek("FOR")) return parseForStmt();
        if (tokens.peek("RETURN")) return parseReturnStmt();
        return parseExpressionOrAssignmentStmt();
    }

    private Ast.Stmt parseLetStmt() throws ParseException {
        if (!tokens.match("LET")) {
            throw new ParseException("Expected LET.", tokens.getNext());
        }
        if (!tokens.peek(Token.Type.IDENTIFIER)) {
            throw new ParseException("Expected identifier.", tokens.getNext());
        }
        String name = tokens.get(0).literal();
        tokens.match(Token.Type.IDENTIFIER);

        Optional<Ast.Expr> value = Optional.empty();
        if (tokens.match("=")) {
            value = Optional.of(parseExpr());
        }

        if (!tokens.match(";")) {
            throw new ParseException("Expected ';'.", tokens.getNext());
        }
        return new Ast.Stmt.Let(name, value);
    }

    private Ast.Stmt parseDefStmt() throws ParseException {
        if (!tokens.match("DEF")) {
            throw new ParseException("Expected DEF.", tokens.getNext());
        }
        if (!tokens.peek(Token.Type.IDENTIFIER)) {
            throw new ParseException("Expected identifier.", tokens.getNext());
        }
        String name = tokens.get(0).literal();
        tokens.match(Token.Type.IDENTIFIER);

        if (!tokens.match("(")) {
            throw new ParseException("Expected '('.", tokens.getNext());
        }

        List<String> params = new ArrayList<>();
        if (!tokens.peek(")")) {
            if (!tokens.peek(Token.Type.IDENTIFIER)) {
                throw new ParseException("Expected identifier.", tokens.getNext());
            }
            params.add(tokens.get(0).literal());
            tokens.match(Token.Type.IDENTIFIER);
            while (tokens.match(",")) {
                if (!tokens.peek(Token.Type.IDENTIFIER)) {
                    throw new ParseException("Expected identifier.", tokens.getNext());
                }
                params.add(tokens.get(0).literal());
                tokens.match(Token.Type.IDENTIFIER);
            }
        }

        if (!tokens.match(")")) {
            throw new ParseException("Expected ')'.", tokens.getNext());
        }
        if (!tokens.match("DO")) {
            throw new ParseException("Expected DO.", tokens.getNext());
        }

        List<Ast.Stmt> body = new ArrayList<>();
        while (tokens.has(0) && !tokens.peek("END")) {
            body.add(parseStmt());
        }

        if (!tokens.match("END")) {
            throw new ParseException("Expected END.", tokens.getNext());
        }

        return new Ast.Stmt.Def(name, params, body);
    }

    private Ast.Stmt parseIfStmt() throws ParseException {
        if (!tokens.match("IF")) {
            throw new ParseException("Expected IF.", tokens.getNext());
        }

        Ast.Expr condition = parseExpr();

        if (!tokens.match("DO")) {
            throw new ParseException("Expected DO.", tokens.getNext());
        }

        List<Ast.Stmt> thenStmts = new ArrayList<>();
        while (tokens.has(0) && !tokens.peek("ELSE") && !tokens.peek("END")) {
            thenStmts.add(parseStmt());
        }

        List<Ast.Stmt> elseStmts = new ArrayList<>();
        if (tokens.match("ELSE")) {
            while (tokens.has(0) && !tokens.peek("END")) {
                elseStmts.add(parseStmt());
            }
        }

        if (!tokens.match("END")) {
            throw new ParseException("Expected END.", tokens.getNext());
        }

        return new Ast.Stmt.If(condition, thenStmts, elseStmts);
    }

    private Ast.Stmt parseForStmt() throws ParseException {
        if (!tokens.match("FOR")) {
            throw new ParseException("Expected FOR.", tokens.getNext());
        }
        if (!tokens.peek(Token.Type.IDENTIFIER)) {
            throw new ParseException("Expected identifier.", tokens.getNext());
        }
        String name = tokens.get(0).literal();
        tokens.match(Token.Type.IDENTIFIER);

        if (!tokens.match("IN")) {
            throw new ParseException("Expected IN.", tokens.getNext());
        }

        Ast.Expr value = parseExpr();

        if (!tokens.match("DO")) {
            throw new ParseException("Expected DO.", tokens.getNext());
        }

        List<Ast.Stmt> body = new ArrayList<>();
        while (tokens.has(0) && !tokens.peek("END")) {
            body.add(parseStmt());
        }

        if (!tokens.match("END")) {
            throw new ParseException("Expected END.", tokens.getNext());
        }

        return new Ast.Stmt.For(name, value, body);
    }

    private Ast.Stmt parseReturnStmt() throws ParseException {
        if (!tokens.match("RETURN")) {
            throw new ParseException("Expected RETURN.", tokens.getNext());
        }

        if (tokens.match("IF")) {
            Ast.Expr condition = parseExpr();
            if (!tokens.match(";")) {
                throw new ParseException("Expected ';'.", tokens.getNext());
            }
            return new Ast.Stmt.If(
                    condition,
                    List.of(new Ast.Stmt.Return(Optional.empty())),
                    List.of()
            );
        }

        Optional<Ast.Expr> value = Optional.empty();
        if (!tokens.peek(";")) {
            value = Optional.of(parseExpr());
        }

        if (!tokens.match(";")) {
            throw new ParseException("Expected ';'.", tokens.getNext());
        }

        return new Ast.Stmt.Return(value);
    }

    private Ast.Stmt parseExpressionOrAssignmentStmt() throws ParseException {
        Ast.Expr left = parseExpr();

        if (tokens.match("=")) {
            Ast.Expr right = parseExpr();
            if (!tokens.match(";")) {
                throw new ParseException("Expected ';'.", tokens.getNext());
            }
            return new Ast.Stmt.Assignment(left, right);
        }

        if (!tokens.match(";")) {
            throw new ParseException("Expected ';'.", tokens.getNext());
        }
        return new Ast.Stmt.Expression(left);
    }

    private Ast.Expr parseExpr() throws ParseException {
        return parseLogicalExpr();
    }

    private Ast.Expr parseLogicalExpr() throws ParseException {
        Ast.Expr expr = parseComparisonExpr();
        while (tokens.peek("AND") || tokens.peek("OR")) {
            String op = tokens.get(0).literal();
            tokens.match(op);
            Ast.Expr right = parseComparisonExpr();
            expr = new Ast.Expr.Binary(op, expr, right);
        }
        return expr;
    }

    private Ast.Expr parseComparisonExpr() throws ParseException {
        Ast.Expr expr = parseAdditiveExpr();
        while (tokens.peek("<")
                || tokens.peek("<=") || tokens.peek(">")
                || tokens.peek(">=") || tokens.peek("==")
                || tokens.peek("!=")) {
            String op = tokens.get(0).literal();
            tokens.match(op);
            Ast.Expr right = parseAdditiveExpr();
            expr = new Ast.Expr.Binary(op, expr, right);
        }
        return expr;
    }

    private Ast.Expr parseAdditiveExpr() throws ParseException {
        Ast.Expr expr = parseMultiplicativeExpr();
        while (tokens.peek("+") || tokens.peek("-")) {
            String op = tokens.get(0).literal();
            tokens.match(op);
            Ast.Expr right = parseMultiplicativeExpr();
            expr = new Ast.Expr.Binary(op, expr, right);
        }
        return expr;
    }

    private Ast.Expr parseMultiplicativeExpr() throws ParseException {
        Ast.Expr expr = parseSecondaryExpr();
        while (tokens.peek("*") || tokens.peek("/")) {
            String op = tokens.get(0).literal();
            tokens.match(op);
            Ast.Expr right = parseSecondaryExpr();
            expr = new Ast.Expr.Binary(op, expr, right);
        }
        return expr;
    }

    private Ast.Expr parseSecondaryExpr() throws ParseException {
        Ast.Expr expr = parsePrimaryExpr();
        while (tokens.peek(".")) {
            expr = parsePropertyOrMethod(expr);
        }
        return expr;
    }

    private Ast.Expr parsePropertyOrMethod(Ast.Expr receiver) throws ParseException {
        if (!tokens.match(".")) {
            throw new ParseException("Expected '.'.", tokens.getNext());
        }
        if (!tokens.peek(Token.Type.IDENTIFIER)) {
            throw new ParseException("Expected identifier after '.'.", tokens.getNext());
        }

        String name = tokens.get(0).literal();
        tokens.match(Token.Type.IDENTIFIER);

        if (tokens.match("(")) {
            List<Ast.Expr> args = new ArrayList<>();
            if (!tokens.peek(")")) {
                args.add(parseExpr());
                while (tokens.match(",")) {
                    args.add(parseExpr());
                }
            }
            if (!tokens.match(")")) {
                throw new ParseException("Expected ')'.", tokens.getNext());
            }
            return new Ast.Expr.Method(receiver, name, args);
        }

        return new Ast.Expr.Property(receiver, name);
    }

    private Ast.Expr parsePrimaryExpr() throws ParseException {
        if (tokens.peek("NIL")
                || tokens.peek("TRUE") || tokens.peek("FALSE")
                || tokens.peek(Token.Type.INTEGER) || tokens.peek(Token.Type.DECIMAL)
                || tokens.peek(Token.Type.CHARACTER) || tokens.peek(Token.Type.STRING)) {
            return parseLiteralExpr();
        } else if (tokens.peek("(")) {
            return parseGroupExpr();
        } else if (tokens.peek("OBJECT")) {
            return parseObjectExpr();
        } else if (tokens.peek(Token.Type.IDENTIFIER)) {
            return parseVariableOrFunctionExpr();
        }

        throw new ParseException("Expected primary expression.", tokens.getNext());
    }

    private Ast.Expr parseLiteralExpr() throws ParseException {
        if (tokens.match("NIL")) {
            return new Ast.Expr.Literal(null);
        } else if (tokens.match("TRUE")) {
            return new Ast.Expr.Literal(true);
        } else if (tokens.match("FALSE")) {
            return new Ast.Expr.Literal(false);
        } else if (tokens.peek(Token.Type.INTEGER)) {
            String lit = tokens.get(0).literal();
            tokens.match(Token.Type.INTEGER);
            return new Ast.Expr.Literal(new java.math.BigInteger(lit));
        } else if (tokens.peek(Token.Type.DECIMAL)) {
            String lit = tokens.get(0).literal();
            tokens.match(Token.Type.DECIMAL);
            return new Ast.Expr.Literal(new java.math.BigDecimal(lit));
        } else if (tokens.peek(Token.Type.CHARACTER)) {
            String raw = tokens.get(0).literal();
            tokens.match(Token.Type.CHARACTER);

            if (raw.length() == 3 && raw.charAt(0) == '\'' && raw.charAt(2) == '\'') {
                return new Ast.Expr.Literal(raw.charAt(1));
            }
            throw new ParseException("Invalid character literal.", tokens.getNext());
        } else if (tokens.peek(Token.Type.STRING)) {
            String raw = tokens.get(0).literal();
            tokens.match(Token.Type.STRING);

            if (raw.length() < 2 || raw.charAt(0) != '"' || raw.charAt(raw.length() - 1) != '"') {
                throw new ParseException("Invalid string literal.", tokens.getNext());
            }
            String body = raw.substring(1, raw.length() - 1);

            body = body.replace("\\n", "\n");

            return new Ast.Expr.Literal(body);
        }

        throw new ParseException("Expected literal.", tokens.getNext());
    }

    private Ast.Expr parseGroupExpr() throws ParseException {
        if (!tokens.match("(")) {
            throw new ParseException("Expected '('.", tokens.getNext());
        }
        if (tokens.peek(")")) {
            throw new ParseException("Expected expression.", tokens.getNext());
        }

        Ast.Expr expr = parseExpr();

        if (!tokens.match(")")) {
            throw new ParseException("Expected ')'.", tokens.getNext());
        }
        return new Ast.Expr.Group(expr);
    }

    private Ast.Expr parseObjectExpr() throws ParseException {
        if (!tokens.match("OBJECT")) {
            throw new ParseException("Expected OBJECT.", tokens.getNext());
        }

        Optional<String> name = Optional.empty();
        if (tokens.peek(Token.Type.IDENTIFIER) && !tokens.peek("DO")) {
            name = Optional.of(tokens.get(0).literal());
            tokens.match(Token.Type.IDENTIFIER);
        }

        if (!tokens.match("DO")) {
            throw new ParseException("Expected DO.", tokens.getNext());
        }

        List<Ast.Stmt.Let> fields = new ArrayList<>();
        while (tokens.peek("LET")) {
            fields.add((Ast.Stmt.Let) parseLetStmt());
        }

        List<Ast.Stmt.Def> methods = new ArrayList<>();
        while (tokens.peek("DEF")) {
            methods.add((Ast.Stmt.Def) parseDefStmt());
        }

        if (!tokens.match("END")) {
            throw new ParseException("Expected END.", tokens.getNext());
        }

        return new Ast.Expr.ObjectExpr(name, fields, methods);
    }

    private Ast.Expr parseVariableOrFunctionExpr() throws ParseException {
        if (!tokens.peek(Token.Type.IDENTIFIER)) {
            throw new ParseException("Expected identifier.", tokens.getNext());
        }
        String name = tokens.get(0).literal();
        tokens.match(Token.Type.IDENTIFIER);

        if (tokens.match("(")) {
            List<Ast.Expr> args = new ArrayList<>();
            if (!tokens.peek(")")) {
                args.add(parseExpr());
                while (tokens.match(",")) {
                    args.add(parseExpr());
                }
            }
            if (!tokens.match(")")) {
                throw new ParseException("Expected ')'.", tokens.getNext());
            }
            return new Ast.Expr.Function(name, args);
        }

        return new Ast.Expr.Variable(name);
    }

    private static final class TokenStream {

        private final List<Token> tokens;
        private int index = 0;

        private TokenStream(List<Token> tokens) {
            this.tokens = tokens;
        }

        /**
         * Returns true if there is a token at (index + offset).
         */
        public boolean has(int offset) {
            return index + offset < tokens.size();
        }

        /**
         * Returns the token at (index + offset).
         */
        public Token get(int offset) {
            Preconditions.checkState(has(offset));
            return tokens.get(index + offset);
        }

        /**
         * Returns the next token, if present.
         */
        public Optional<Token> getNext() {
            return index < tokens.size() ? Optional.of(tokens.get(index)) : Optional.empty();
        }

        /**
         * Returns true if the next characters match their corresponding
         * pattern. Each pattern is either a {@link Token.Type}, matching tokens
         * of that type, or a {@link String}, matching tokens with that literal.
         * In effect, {@code new Token(Token.Type.IDENTIFIER, "literal")} is
         * matched by both {@code peek(Token.Type.IDENTIFIER)} and
         * {@code peek("literal")}.
         */
        public boolean peek(Object... patterns) {
            if (!has(patterns.length - 1)) {
                return false;
            }
            for (int offset = 0; offset < patterns.length; offset++) {
                var token = tokens.get(index + offset);
                var pattern = patterns[offset];
                Preconditions.checkState(pattern instanceof Token.Type || pattern instanceof String, pattern);
                if (!token.type().equals(pattern) && !token.literal().equals(pattern)) {
                    return false;
                }
            }
            return true;
        }

        /**
         * Equivalent to peek, but also advances the token stream.
         */
        public boolean match(Object... patterns) {
            var peek = peek(patterns);
            if (peek) {
                index += patterns.length;
            }
            return peek;
        }

    }

}
