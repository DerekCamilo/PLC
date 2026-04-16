package plc.project.analyzer;

import plc.project.parser.Ast;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.HashSet;
import java.util.List;
import java.util.Optional;
import java.util.Set;

public final class Analyzer implements Ast.Visitor<Type, AnalyzeException> {

    private Context context;

    public Analyzer(Scope scope) {
        this.context = new Context(scope, Optional.empty(), new HashSet<>(), false);
    }

    public Context getContext() {
        return context;
    }

    @Override
    public Type visit(Ast.Source ast) throws AnalyzeException {
        Type type = Type.NIL;
        for (var statement : ast.statements()) {
            type = visit(statement);
        }
        return type;
    }

    @Override
    public Type visit(Ast.Stmt.Let ast) throws AnalyzeException {
        Type variableType;
        if (ast.type().isPresent()) {
            variableType = requireType(ast.type(), ast);
        } else if (ast.value().isPresent()) {
            variableType = visit(ast.value().get());
        } else {
            variableType = Type.DYNAMIC;
        }

        if (ast.value().isPresent()) {
            Type valueType = visit(ast.value().get());
            if (!valueType.isSubtypeOf(variableType)) {
                throw new AnalyzeException("Initializer is not a subtype of variable type.", ast);
            }
        }

        try {
            context.scope().declare(ast.name(), variableType);
        } catch (IllegalStateException e) {
            throw new AnalyzeException("Variable already defined.", ast);
        }

        if (ast.value().isPresent()) {
            context.uninitialized().remove(ast.name());
        } else {
            context.uninitialized().add(ast.name());
        }

        return variableType;
    }

    @Override
    public Type visit(Ast.Stmt.Def ast) throws AnalyzeException {
        java.util.ArrayList<Type> parameterTypes = new java.util.ArrayList<>();
        for (var parameterType : ast.parameterTypes()) {
            parameterTypes.add(parameterType.isPresent() ? requireType(parameterType, ast) : Type.DYNAMIC);
        }
        while (parameterTypes.size() < ast.parameters().size()) {
            parameterTypes.add(Type.DYNAMIC);
        }

        Type returnType = ast.returnType().isPresent()
                ? requireType(ast.returnType(), ast)
                : Type.DYNAMIC;

        Type.Function functionType = new Type.Function(parameterTypes, returnType);

        try {
            context.scope().declare(ast.name(), functionType);
        } catch (IllegalStateException e) {
            throw new AnalyzeException("Function already defined.", ast);
        }

        Context parent = context;
        context = new Context(new Scope(parent.scope()), Optional.of(functionType), new HashSet<>(parent.uninitialized()), false);

        for (int i = 0; i < ast.parameters().size(); i++) {
            context.scope().declare(ast.parameters().get(i), parameterTypes.get(i));
            context.uninitialized().remove(ast.parameters().get(i));
        }

        for (var statement : ast.body()) {
            visit(statement);
        }

        if (!returnType.equals(Type.NIL)
                && !returnType.equals(Type.DYNAMIC)
                && !context.returns()) {
            throw new AnalyzeException("Missing return statement.", ast);
        }

        context = parent;
        return functionType;
    }

    @Override
    public Type visit(Ast.Stmt.If ast) throws AnalyzeException {
        Type conditionType = visit(ast.condition());
        if (!conditionType.isSubtypeOf(Type.BOOLEAN)) {
            throw new AnalyzeException("If condition must be Boolean.", ast);
        }

        Context parent = context;

        Context thenContext = new Context(parent);
        context = thenContext;
        for (var statement : ast.thenBody()) {
            visit(statement);
        }

        Context elseContext = new Context(parent);
        context = elseContext;
        for (var statement : ast.elseBody()) {
            visit(statement);
        }

        context = parent;
        context.merge(List.of(thenContext, elseContext));
        return Type.DYNAMIC;
    }

    @Override
    public Type visit(Ast.Stmt.For ast) throws AnalyzeException {
        Type expressionType = visit(ast.expression());
        if (!expressionType.isSubtypeOf(Type.ITERABLE)) {
            throw new AnalyzeException("For loop expression must be Iterable.", ast);
        }

        Context parent = context;
        context = new Context(parent);
        context.scope().declare(ast.name(), Type.INTEGER);
        context.uninitialized().remove(ast.name());

        for (var statement : ast.body()) {
            visit(statement);
        }

        context = parent;
        return Type.NIL;
    }

    @Override
    public Type visit(Ast.Stmt.Return ast) throws AnalyzeException {
        if (context.function().isEmpty()) {
            throw new AnalyzeException("Return statement is outside a function.", ast);
        }

        Type valueType = ast.value().isPresent() ? visit(ast.value().get()) : Type.NIL;
        if (!valueType.isSubtypeOf(context.function().get().returns())) {
            throw new AnalyzeException("Return value is not a subtype of the function return type.", ast);
        }

        context.returns(true);
        return valueType;
    }

    @Override
    public Type visit(Ast.Stmt.Expression ast) throws AnalyzeException {
        return visit(ast.expression());
    }

    @Override
    public Type visit(Ast.Stmt.Assignment ast) throws AnalyzeException {
        Type valueType = visit(ast.value());

        if (ast.expression() instanceof Ast.Expr.Variable variable) {
            Type variableType = context.scope().resolve(variable.name())
                    .orElseThrow(() -> new AnalyzeException("Undefined variable.", ast));
            if (!valueType.isSubtypeOf(variableType)) {
                throw new AnalyzeException("Assigned value is not a subtype of variable type.", ast);
            }
            context.uninitialized().remove(variable.name());
            return valueType;
        } else if (ast.expression() instanceof Ast.Expr.Property property) {
            Type receiverType = visit(property.receiver());
            Type propertyType = resolvePropertyType(receiverType, property.name(), ast);
            if (!valueType.isSubtypeOf(propertyType)) {
                throw new AnalyzeException("Assigned value is not a subtype of property type.", ast);
            }
            return valueType;
        } else {
            throw new AnalyzeException("Invalid assignment target.", ast);
        }
    }

    @Override
    public Type visit(Ast.Expr.Literal ast) throws AnalyzeException {
        return switch (ast.value()) {
            case null -> Type.NIL;
            case Boolean _ -> Type.BOOLEAN;
            case BigInteger _ -> Type.INTEGER;
            case BigDecimal _ -> Type.DECIMAL;
            case Character _ -> Type.CHARACTER;
            case String _ -> Type.STRING;
            default -> throw new AssertionError(ast.value().getClass());
        };
    }

    @Override
    public Type visit(Ast.Expr.Group ast) throws AnalyzeException {
        return visit(ast.expression());
    }

    @Override
    public Type visit(Ast.Expr.Binary ast) throws AnalyzeException {
        Type left = visit(ast.left());
        Type right = visit(ast.right());

        return switch (ast.operator()) {
            case "AND", "OR", "&&", "||" -> {
                if (!left.isSubtypeOf(Type.BOOLEAN) || !right.isSubtypeOf(Type.BOOLEAN)) {
                    throw new AnalyzeException("Logical operands must be Boolean.", ast);
                }
                yield Type.BOOLEAN;
            }
            case "==", "!=" -> {
                if (!(left.isSubtypeOf(right) || right.isSubtypeOf(left))) {
                    throw new AnalyzeException("Equality operands must be compatible.", ast);
                }
                yield Type.BOOLEAN;
            }
            case "<", "<=", ">", ">=" -> {
                if (!left.isSubtypeOf(Type.COMPARABLE) || !right.isSubtypeOf(Type.COMPARABLE)) {
                    throw new AnalyzeException("Comparison operands must be Comparable.", ast);
                }
                if (!(left.isSubtypeOf(right) || right.isSubtypeOf(left))) {
                    throw new AnalyzeException("Comparison operands must be compatible.", ast);
                }
                yield Type.BOOLEAN;
            }
            case "+" -> {
                if (left.equals(Type.DYNAMIC) && right.equals(Type.DYNAMIC)) {
                    yield Type.DYNAMIC;
                } else if (left.equals(Type.STRING) || right.equals(Type.STRING)) {
                    yield Type.STRING;
                } else if (left.isSubtypeOf(Type.INTEGER) && right.isSubtypeOf(Type.INTEGER)) {
                    yield Type.INTEGER;
                } else if (left.isSubtypeOf(Type.DECIMAL) && right.isSubtypeOf(Type.DECIMAL)) {
                    yield Type.DECIMAL;
                } else if (left.equals(Type.DYNAMIC) && right.isSubtypeOf(Type.INTEGER)) {
                    yield Type.INTEGER;
                } else if (right.equals(Type.DYNAMIC) && left.isSubtypeOf(Type.INTEGER)) {
                    yield Type.INTEGER;
                } else if (left.equals(Type.DYNAMIC) && right.isSubtypeOf(Type.DECIMAL)) {
                    yield Type.DECIMAL;
                } else if (right.equals(Type.DYNAMIC) && left.isSubtypeOf(Type.DECIMAL)) {
                    yield Type.DECIMAL;
                } else {
                    throw new AnalyzeException("Invalid operands for +.", ast);
                }
            }
            case "-", "*", "/" -> {
                if (left.equals(Type.DYNAMIC) && right.equals(Type.DYNAMIC)) {
                    yield Type.DYNAMIC;
                } else if (left.isSubtypeOf(Type.INTEGER) && right.isSubtypeOf(Type.INTEGER)) {
                    yield Type.INTEGER;
                } else if (left.isSubtypeOf(Type.DECIMAL) && right.isSubtypeOf(Type.DECIMAL)) {
                    yield Type.DECIMAL;
                } else if (left.equals(Type.DYNAMIC) && right.isSubtypeOf(Type.INTEGER)) {
                    yield Type.INTEGER;
                } else if (right.equals(Type.DYNAMIC) && left.isSubtypeOf(Type.INTEGER)) {
                    yield Type.INTEGER;
                } else if (left.equals(Type.DYNAMIC) && right.isSubtypeOf(Type.DECIMAL)) {
                    yield Type.DECIMAL;
                } else if (right.equals(Type.DYNAMIC) && left.isSubtypeOf(Type.DECIMAL)) {
                    yield Type.DECIMAL;
                } else {
                    throw new AnalyzeException("Invalid arithmetic operands.", ast);
                }
            }
            default -> throw new AnalyzeException("Unknown binary operator.", ast);
        };
    }

    @Override
    public Type visit(Ast.Expr.Variable ast) throws AnalyzeException {
        Type type = context.scope().resolve(ast.name())
                .orElseThrow(() -> new AnalyzeException("Undefined variable.", ast));

        if (context.uninitialized().contains(ast.name())) {
            throw new AnalyzeException("Variable is uninitialized.", ast);
        }

        return type;
    }

    @Override
    public Type visit(Ast.Expr.Property ast) throws AnalyzeException {
        Type receiverType = visit(ast.receiver());
        return resolvePropertyType(receiverType, ast.name(), ast);
    }

    @Override
    public Type visit(Ast.Expr.Function ast) throws AnalyzeException {
        Type type = context.scope().resolve(ast.name())
                .orElseThrow(() -> new AnalyzeException("Undefined function.", ast));

        if (!(type instanceof Type.Function function)) {
            throw new AnalyzeException("Referenced name is not a function.", ast);
        }

        if (function.parameters().size() != ast.arguments().size()) {
            throw new AnalyzeException("Incorrect function arity.", ast);
        }

        for (int i = 0; i < ast.arguments().size(); i++) {
            Type argumentType = visit(ast.arguments().get(i));
            Type parameterType = function.parameters().get(i);
            if (!argumentType.isSubtypeOf(parameterType)) {
                throw new AnalyzeException("Function argument is not a subtype of parameter type.", ast);
            }
        }

        return function.returns();
    }

    @Override
    public Type visit(Ast.Expr.Method ast) throws AnalyzeException {
        Type receiverType = visit(ast.receiver());
        Type methodType = resolvePropertyType(receiverType, ast.name(), ast);

        if (!(methodType instanceof Type.Function function)) {
            throw new AnalyzeException("Referenced property is not a method.", ast);
        }

        if (function.parameters().size() != ast.arguments().size()) {
            throw new AnalyzeException("Incorrect method arity.", ast);
        }

        for (int i = 0; i < ast.arguments().size(); i++) {
            Type argumentType = visit(ast.arguments().get(i));
            Type parameterType = function.parameters().get(i);
            if (!argumentType.isSubtypeOf(parameterType)) {
                throw new AnalyzeException("Method argument is not a subtype of parameter type.", ast);
            }
        }

        return function.returns();
    }

    @Override
    public Type visit(Ast.Expr.ObjectExpr ast) throws AnalyzeException {
        Type.ObjectType objectType = new Type.ObjectType(ast.name(), new Scope(null));

        Context parent = context;
        context = new Context(objectType.scope(), Optional.empty(), new HashSet<>(), false);

        for (var field : ast.fields()) {
            Type fieldType;
            if (field.type().isPresent()) {
                fieldType = requireType(field.type(), field);
            } else if (field.value().isPresent()) {
                fieldType = visit(field.value().get());
            } else {
                fieldType = Type.DYNAMIC;
            }

            if (field.value().isPresent()) {
                Type valueType = visit(field.value().get());
                if (!valueType.isSubtypeOf(fieldType)) {
                    throw new AnalyzeException("Field initializer is not a subtype of field type.", field);
                }
            }

            context.scope().declare(field.name(), fieldType);
            if (field.value().isEmpty()) {
                context.uninitialized().add(field.name());
            }
        }

        for (var method : ast.methods()) {
            java.util.ArrayList<Type> parameterTypes = new java.util.ArrayList<>();
            for (var parameterType : method.parameterTypes()) {
                parameterTypes.add(parameterType.isPresent() ? requireType(parameterType, method) : Type.DYNAMIC);
            }
            while (parameterTypes.size() < method.parameters().size()) {
                parameterTypes.add(Type.DYNAMIC);
            }

            Type returnType = method.returnType().isPresent()
                    ? requireType(method.returnType(), method)
                    : Type.DYNAMIC;

            Type.Function functionType = new Type.Function(parameterTypes, returnType);
            context.scope().declare(method.name(), functionType);

            Context methodParent = context;
            context = new Context(new Scope(methodParent.scope()), Optional.of(functionType), new HashSet<>(methodParent.uninitialized()), false);

            for (int i = 0; i < method.parameters().size(); i++) {
                context.scope().declare(method.parameters().get(i), parameterTypes.get(i));
                context.uninitialized().remove(method.parameters().get(i));
            }

            for (var statement : method.body()) {
                visit(statement);
            }

            context = methodParent;
        }

        context = parent;
        return objectType;
    }

    public static final class ContextHooks {

        public static Set<String> mergeUninitialized(List<Set<String>> children) {
            Set<String> result = new HashSet<>();
            for (var child : children) {
                result.addAll(child);
            }
            return result;
        }

        public static boolean mergeReturns(List<Boolean> children) {
            return !children.isEmpty() && children.stream().allMatch(Boolean::booleanValue);
        }

    }

    public static final class EnvironmentHooks {

        public static final Type SQRT = new Type.Function(List.of(Type.DECIMAL), Type.DECIMAL);
        public static final Type RANGE = new Type.Function(List.of(Type.INTEGER, Type.INTEGER), Type.ITERABLE);

    }

    public static final class TypeHooks {

        public static boolean isSubtypeOf(Type subtype, Type supertype) {
            if (subtype.equals(supertype)) {
                return true;
            }
            if (supertype.equals(Type.ANY)) {
                return true;
            }
            if (subtype.equals(Type.DYNAMIC) || supertype.equals(Type.DYNAMIC)) {
                return true;
            }
            if (supertype.equals(Type.EQUATABLE)) {
                return subtype.equals(Type.NIL)
                        || subtype.equals(Type.BOOLEAN)
                        || subtype.equals(Type.INTEGER)
                        || subtype.equals(Type.DECIMAL)
                        || subtype.equals(Type.CHARACTER)
                        || subtype.equals(Type.STRING)
                        || subtype.equals(Type.COMPARABLE)
                        || subtype.equals(Type.ITERABLE)
                        || subtype instanceof Type.ObjectType;
            }
            if (supertype.equals(Type.COMPARABLE)) {
                return subtype.equals(Type.BOOLEAN)
                        || subtype.equals(Type.INTEGER)
                        || subtype.equals(Type.DECIMAL)
                        || subtype.equals(Type.CHARACTER)
                        || subtype.equals(Type.STRING);
            }
            if (subtype instanceof Type.ObjectType objectSubtype) {
                Optional<Type> prototype = objectSubtype.scope().get("prototype");
                if (prototype.isPresent()) {
                    return isSubtypeOf(prototype.get(), supertype);
                }
            }
            return false;
        }

    }

    private Type requireType(Optional<String> name, Ast ast) throws AnalyzeException {
        if (name.isEmpty()) {
            throw new AnalyzeException("Missing type.", ast);
        }
        Type type = Environment.TYPES.get(name.get());
        if (type == null) {
            throw new AnalyzeException("Unknown type: " + name.get(), ast);
        }
        return type;
    }

    private Type resolvePropertyType(Type receiverType, String name, Ast ast) throws AnalyzeException {
        if (receiverType.equals(Type.DYNAMIC)) {
            return Type.DYNAMIC;
        }
        if (!(receiverType instanceof Type.ObjectType objectType)) {
            throw new AnalyzeException("Receiver is not an object.", ast);
        }

        Type property = findProperty(objectType, name);
        if (property == null) {
            throw new AnalyzeException("Undefined property: " + name, ast);
        }
        return property;
    }

    private Type findProperty(Type.ObjectType objectType, String name) {
        Optional<Type> direct = objectType.scope().get(name);
        if (direct.isPresent()) {
            return direct.get();
        }

        Optional<Type> prototype = objectType.scope().get("prototype");
        if (prototype.isPresent() && prototype.get() instanceof Type.ObjectType prototypeObject) {
            return findProperty(prototypeObject, name);
        }

        return null;
    }

}