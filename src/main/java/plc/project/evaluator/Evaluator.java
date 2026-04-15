package plc.project.evaluator;

import plc.project.parser.Ast;

import java.util.List;
import java.util.Optional;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.MathContext;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Objects;

public final class Evaluator implements Ast.Visitor<RuntimeValue, EvaluateException> {

    private Scope scope;

    public Evaluator(Scope scope) {
        this.scope = scope;
    }

    public Scope getScope() {
        return scope;
    }

    private static final class Return extends RuntimeException {
        private final RuntimeValue value;

        private Return(RuntimeValue value) {
            this.value = value;
        }
    }

    @Override
    public RuntimeValue visit(Ast.Source ast) throws EvaluateException {
        RuntimeValue value = new RuntimeValue.Primitive(null);
        try {
            for (var stmt : ast.statements()) {
                value = visit(stmt);
            }
            return value;
        } catch (Return r) {
            throw new EvaluateException("Return outside function.", ast);
        }
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Let ast) throws EvaluateException {
        if (scope.get(ast.name()).isPresent()) {
            throw new EvaluateException("Variable is already defined.", ast);
        }
        RuntimeValue value = ast.value().isPresent()
                ? visit(ast.value().get())
                : new RuntimeValue.Primitive(null);
        scope.define(ast.name(), value);
        return value;
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Def ast) throws EvaluateException {
        if (scope.get(ast.name()).isPresent()) {
            throw new EvaluateException("Function is already defined.", ast);
        }

        for (var parameter : ast.parameters()) {
            if (ast.parameters().stream().filter(parameter::equals).count() > 1) {
                throw new EvaluateException("Duplicate parameter.", ast);
            }
        }

        var definingScope = scope;
        var function = new RuntimeValue.Function(ast.name(), arguments -> {
            if (arguments.size() != ast.parameters().size()) {
                throw new EvaluateException("Invalid argument count.", ast);
            }

            var previous = scope;
            scope = new Scope(definingScope);
            try {
                for (int i = 0; i < ast.parameters().size(); i++) {
                    scope.define(ast.parameters().get(i), arguments.get(i));
                }

                scope = new Scope(scope);
                try {
                    for (var stmt : ast.body()) {
                        visit(stmt);
                    }
                    return new RuntimeValue.Primitive(null);
                } catch (Return r) {
                    return r.value;
                }
            } finally {
                scope = previous;
            }
        });

        scope.define(ast.name(), function);
        return function;
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.If ast) throws EvaluateException {
        var condition = visit(ast.condition());
        var booleanValue = requireType(condition, Boolean.class)
                .orElseThrow(() -> new EvaluateException("Condition must be a Boolean.", ast.condition()));
        var previous = scope;
        scope = new Scope(previous);
        try {
            RuntimeValue value = new RuntimeValue.Primitive(null);
            for (var stmt : booleanValue ? ast.thenBody() : ast.elseBody()) {
                value = visit(stmt);
            }
            return value;
        } finally {
            scope = previous;
        }
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.For ast) throws EvaluateException {
        var value = visit(ast.expression());
        var iterable = requireType(value, Iterable.class)
                .orElseThrow(() -> new EvaluateException("Expected iterable.", ast.expression()));

        for (var element : iterable) {
            var previous = scope;
            scope = new Scope(previous);
            try {
                RuntimeValue runtimeElement = (RuntimeValue) element;
                scope.define(ast.name(), runtimeElement);
                scope = new Scope(scope);
                for (var stmt : ast.body()) {
                    visit(stmt);
                }
            } finally {
                scope = previous;
            }
        }

        return new RuntimeValue.Primitive(null);
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Return ast) throws EvaluateException {
        RuntimeValue value = ast.value().isPresent()
                ? visit(ast.value().get())
                : new RuntimeValue.Primitive(null);
        throw new Return(value);
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Expression ast) throws EvaluateException {
        return visit(ast.expression());
    }

    @Override
    public RuntimeValue visit(Ast.Stmt.Assignment ast) throws EvaluateException {
        var value = visit(ast.value());

        if (ast.expression() instanceof Ast.Expr.Variable variable) {
            if (scope.resolve(variable.name()).isEmpty()) {
                throw new EvaluateException("Variable is not defined.", variable);
            }
            scope.assign(variable.name(), value);
            return value;
        }

        if (ast.expression() instanceof Ast.Expr.Property property) {
            var receiver = visit(property.receiver());
            var object = requireType(receiver, RuntimeValue.ObjectValue.class)
                    .orElseThrow(() -> new EvaluateException("Receiver must be an object.", property.receiver()));

            if (object.scope().get(property.name()).isPresent()) {
                object.scope().assign(property.name(), value);
                return value;
            }

            var prototype = object.scope().get("prototype");
            if (prototype.isPresent()) {
                var inherited = requireType(prototype.get(), RuntimeValue.ObjectValue.class)
                        .orElseThrow(() -> new EvaluateException("Prototype must be an object.", property));
                visit(new Ast.Expr.Property(new Ast.Expr.Literal(inherited), property.name()));
                object.scope().define(property.name(), value);
                return value;
            }

            throw new EvaluateException("Property is not defined.", property);
        }

        throw new EvaluateException("Invalid assignment receiver.", ast.expression());
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Literal ast) throws EvaluateException {
        return new RuntimeValue.Primitive(ast.value());
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Group ast) throws EvaluateException {
        return visit(ast.expression());
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Binary ast) throws EvaluateException {
        return switch (ast.operator()) {
            case "AND" -> {
                var left = requireType(visit(ast.left()), Boolean.class)
                        .orElseThrow(() -> new EvaluateException("Expected boolean.", ast.left()));
                if (!left) yield new RuntimeValue.Primitive(false);
                var right = requireType(visit(ast.right()), Boolean.class)
                        .orElseThrow(() -> new EvaluateException("Expected boolean.", ast.right()));
                yield new RuntimeValue.Primitive(right);
            }

            case "OR" -> {
                var left = requireType(visit(ast.left()), Boolean.class)
                        .orElseThrow(() -> new EvaluateException("Expected boolean.", ast.left()));
                if (left) yield new RuntimeValue.Primitive(true);
                var right = requireType(visit(ast.right()), Boolean.class)
                        .orElseThrow(() -> new EvaluateException("Expected boolean.", ast.right()));
                yield new RuntimeValue.Primitive(right);
            }

            case "+" -> {
                var left = visit(ast.left());
                var right = visit(ast.right());

                if (requireType(left, String.class).isPresent() || requireType(right, String.class).isPresent()) {
                    yield new RuntimeValue.Primitive(left.print() + right.print());
                }

                var leftInt = requireType(left, BigInteger.class);
                if (leftInt.isPresent()) {
                    var rightInt = requireType(right, BigInteger.class)
                            .orElseThrow(() -> new EvaluateException("Type mismatch.", ast.right()));
                    yield new RuntimeValue.Primitive(leftInt.get().add(rightInt));
                }

                var leftDec = requireType(left, BigDecimal.class)
                        .orElseThrow(() -> new EvaluateException("Invalid type.", ast.left()));
                var rightDec = requireType(right, BigDecimal.class)
                        .orElseThrow(() -> new EvaluateException("Type mismatch.", ast.right()));
                yield new RuntimeValue.Primitive(leftDec.add(rightDec));
            }

            case "-", "*", "/" -> {
                var left = visit(ast.left());

                var leftInt = requireType(left, BigInteger.class);
                if (leftInt.isPresent()) {
                    var rightInt = requireType(visit(ast.right()), BigInteger.class)
                            .orElseThrow(() -> new EvaluateException("Type mismatch.", ast.right()));
                    yield switch (ast.operator()) {
                        case "-" -> new RuntimeValue.Primitive(leftInt.get().subtract(rightInt));
                        case "*" -> new RuntimeValue.Primitive(leftInt.get().multiply(rightInt));
                        default -> new RuntimeValue.Primitive(leftInt.get().divide(rightInt));
                    };
                }

                var leftDec = requireType(left, BigDecimal.class)
                        .orElseThrow(() -> new EvaluateException("Invalid type.", ast.left()));
                var rightDec = requireType(visit(ast.right()), BigDecimal.class)
                        .orElseThrow(() -> new EvaluateException("Type mismatch.", ast.right()));
                yield switch (ast.operator()) {
                    case "-" -> new RuntimeValue.Primitive(leftDec.subtract(rightDec));
                    case "*" -> new RuntimeValue.Primitive(leftDec.multiply(rightDec));
                    default -> new RuntimeValue.Primitive(leftDec.divide(rightDec, 0, RoundingMode.HALF_EVEN));
                };
            }

            case "==" -> new RuntimeValue.Primitive(Objects.equals(visit(ast.left()), visit(ast.right())));
            case "!=" -> new RuntimeValue.Primitive(!Objects.equals(visit(ast.left()), visit(ast.right())));

            case "<", "<=", ">", ">=" -> {
                var left = requireType(visit(ast.left()), RuntimeValue.Primitive.class)
                        .orElseThrow(() -> new EvaluateException("Invalid type.", ast.left()));
                var right = requireType(visit(ast.right()), RuntimeValue.Primitive.class)
                        .orElseThrow(() -> new EvaluateException("Invalid type.", ast.right()));

                if (!(left.value() instanceof Comparable) || left.value() == null || right.value() == null ||
                        !left.value().getClass().equals(right.value().getClass())) {
                    throw new EvaluateException("Type mismatch.", ast);
                }

                int cmp = ((Comparable) left.value()).compareTo(right.value());
                yield new RuntimeValue.Primitive(switch (ast.operator()) {
                    case "<" -> cmp < 0;
                    case "<=" -> cmp <= 0;
                    case ">" -> cmp > 0;
                    default -> cmp >= 0;
                });
            }

            default -> throw new EvaluateException("Unknown operator.", ast);
        };
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Variable ast) throws EvaluateException {
        return scope.resolve(ast.name())
                .orElseThrow(() -> new EvaluateException("Variable is not defined.", ast));
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Property ast) throws EvaluateException {
        var receiver = visit(ast.receiver());
        var object = requireType(receiver, RuntimeValue.ObjectValue.class)
                .orElseThrow(() -> new EvaluateException("Receiver must be an object.", ast.receiver()));

        var current = object;

        while (true) {
            var value = current.scope().get(ast.name());
            if (value.isPresent()) {
                return value.get();
            }

            var prototype = current.scope().get("prototype");
            if (prototype.isEmpty()) {
                break;
            }

            current = requireType(prototype.get(), RuntimeValue.ObjectValue.class)
                    .orElseThrow(() -> new EvaluateException("Prototype must be an object.", ast));
        }

        throw new EvaluateException("Property is not defined.", ast);
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Function ast) throws EvaluateException {
        var value = scope.resolve(ast.name())
                .orElseThrow(() -> new EvaluateException("Function is not defined.", ast));
        var function = requireType(value, RuntimeValue.Function.class)
                .orElseThrow(() -> new EvaluateException("Name is not a function.", ast));
        var arguments = new ArrayList<RuntimeValue>();
        for (var argument : ast.arguments()) {
            arguments.add(visit(argument));
        }
        return function.definition().invoke(arguments);
    }

    @Override
    public RuntimeValue visit(Ast.Expr.Method ast) throws EvaluateException {
        var receiver = visit(ast.receiver());
        var object = requireType(receiver, RuntimeValue.ObjectValue.class)
                .orElseThrow(() -> new EvaluateException("Receiver must be an object.", ast.receiver()));

        RuntimeValue value;
        if (object.scope().get(ast.name()).isPresent()) {
            value = object.scope().get(ast.name()).get();
        } else if (object.scope().get("prototype").isPresent()) {
            var prototype = requireType(object.scope().get("prototype").get(), RuntimeValue.ObjectValue.class)
                    .orElseThrow(() -> new EvaluateException("Prototype must be an object.", ast));
            value = visit(new Ast.Expr.Property(new Ast.Expr.Literal(prototype), ast.name()));
        } else {
            throw new EvaluateException("Method is not defined.", ast);
        }

        var function = requireType(value, RuntimeValue.Function.class)
                .orElseThrow(() -> new EvaluateException("Property is not a function.", ast));

        var arguments = new ArrayList<RuntimeValue>();
        arguments.add(object);
        for (var argument : ast.arguments()) {
            arguments.add(visit(argument));
        }
        return function.definition().invoke(arguments);
    }

    @Override
    public RuntimeValue visit(Ast.Expr.ObjectExpr ast) throws EvaluateException {
        var object = new RuntimeValue.ObjectValue(ast.name(), new Scope(null));

        for (var field : ast.fields()) {
            if (object.scope().get(field.name()).isPresent()) {
                throw new EvaluateException("Field is already defined.", field);
            }
            RuntimeValue value = field.value().isPresent()
                    ? visit(field.value().get())
                    : new RuntimeValue.Primitive(null);
            object.scope().define(field.name(), value);
        }

        for (var methodAst : ast.methods()) {
            if (object.scope().get(methodAst.name()).isPresent()) {
                throw new EvaluateException("Method is already defined.", methodAst);
            }
            if (methodAst.parameters().contains("this")) {
                throw new EvaluateException("Invalid parameter name.", methodAst);
            }
            for (var parameter : methodAst.parameters()) {
                if (methodAst.parameters().stream().filter(parameter::equals).count() > 1) {
                    throw new EvaluateException("Duplicate parameter.", methodAst);
                }
            }

            var definingScope = object.scope();
            var function = new RuntimeValue.Function(methodAst.name(), arguments -> {
                if (arguments.size() != methodAst.parameters().size() + 1) {
                    throw new EvaluateException("Invalid argument count.", methodAst);
                }

                var previous = scope;
                scope = new Scope(definingScope);
                try {
                    scope.define("this", arguments.get(0));
                    for (int i = 0; i < methodAst.parameters().size(); i++) {
                        scope.define(methodAst.parameters().get(i), arguments.get(i + 1));
                    }

                    scope = new Scope(scope);
                    try {
                        for (var stmt : methodAst.body()) {
                            visit(stmt);
                        }
                        return new RuntimeValue.Primitive(null);
                    } catch (Return r) {
                        return r.value;
                    }
                } finally {
                    scope = previous;
                }
            });

            object.scope().define(methodAst.name(), function);
        }

        return object;
    }

    /**
     * Helper function for extracting RuntimeValues of specific types. If type
     * is a subclass of {@link RuntimeValue} the check applies to the value
     * itself, otherwise the value must be a {@link RuntimeValue.Primitive} and
     * the check applies to the primitive value.
     */
    private static <T> Optional<T> requireType(RuntimeValue value, Class<T> type) {
        //To be discussed in lecture
        Optional<Object> unwrapped = RuntimeValue.class.isAssignableFrom(type)
            ? Optional.of(value)
            : requireType(value, RuntimeValue.Primitive.class).map(RuntimeValue.Primitive::value);
        return (Optional<T>) unwrapped.filter(type::isInstance); //cast checked by isInstance
    }

    public static class Environment {

        public static RuntimeValue sqrt(List<RuntimeValue> arguments) throws EvaluateException {
            if (arguments.size() != 1) {
                throw new EvaluateException("Expected 1 argument.");
            }

            var integer = requireType(arguments.get(0), BigInteger.class);
            if (integer.isPresent()) {
                return new RuntimeValue.Primitive(integer.get().sqrt());
            }

            var decimal = requireType(arguments.get(0), BigDecimal.class)
                    .orElseThrow(() -> new EvaluateException("Expected number."));
            return new RuntimeValue.Primitive(decimal.sqrt(MathContext.DECIMAL64).stripTrailingZeros());
        }

        public static RuntimeValue range(List<RuntimeValue> arguments) throws EvaluateException {
            if (arguments.size() != 2) {
                throw new EvaluateException("Expected 2 arguments.");
            }

            var start = requireType(arguments.get(0), BigInteger.class)
                    .orElseThrow(() -> new EvaluateException("Expected integer."));
            var end = requireType(arguments.get(1), BigInteger.class)
                    .orElseThrow(() -> new EvaluateException("Expected integer."));

            if (start.compareTo(end) > 0) {
                throw new EvaluateException("Invalid range.");
            }

            var values = new ArrayList<RuntimeValue>();
            for (var i = start; i.compareTo(end) < 0; i = i.add(BigInteger.ONE)) {
                values.add(new RuntimeValue.Primitive(i));
            }
            return new RuntimeValue.Primitive(values);
        }

    }

}
