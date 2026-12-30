import 'package:test/test.dart';
import 'package:glp_runtime/compiler/lexer.dart';
import 'package:glp_runtime/compiler/parser.dart';
import 'package:glp_runtime/compiler/ast.dart';
import 'package:glp_runtime/compiler/error.dart';
import 'package:glp_runtime/compiler/token.dart';

void main() {
  group('Module Parser - Lexer', () {
    test('lexer recognizes HASH token', () {
      final lexer = Lexer('a # b');
      final tokens = lexer.tokenize();

      expect(tokens.length, 4);  // a, #, b, EOF
      expect(tokens[0].type, TokenType.ATOM);
      expect(tokens[0].lexeme, 'a');
      expect(tokens[1].type, TokenType.HASH);
      expect(tokens[1].lexeme, '#');
      expect(tokens[2].type, TokenType.ATOM);
      expect(tokens[2].lexeme, 'b');
    });

    test('lexer handles module declaration tokens', () {
      final lexer = Lexer('-module(math).');
      final tokens = lexer.tokenize();

      expect(tokens.length, 7);  // -, module, (, math, ), ., EOF
      expect(tokens[0].type, TokenType.MINUS);
      expect(tokens[1].type, TokenType.ATOM);
      expect(tokens[1].lexeme, 'module');
      expect(tokens[2].type, TokenType.LPAREN);
      expect(tokens[3].type, TokenType.ATOM);
      expect(tokens[3].lexeme, 'math');
      expect(tokens[4].type, TokenType.RPAREN);
      expect(tokens[5].type, TokenType.DOT);
    });

    test('lexer handles exported keyword tokens', () {
      final lexer = Lexer('exported procedure foo(Integer?, Integer).');
      final tokens = lexer.tokenize();

      expect(tokens[0].type, TokenType.ATOM);
      expect(tokens[0].lexeme, 'exported');
      expect(tokens[1].type, TokenType.PROCEDURE);
      expect(tokens[1].lexeme, 'procedure');
    });
  });

  group('Module Parser - Module Declaration', () {
    // -module is no longer supported: a module's name is its file/directory
    // path from the program root (modules.tex sec:static-linking).
    test('-module declaration is rejected', () {
      final parser = Parser(Lexer('-module(math).\nfactorial(0, 1).').tokenize());
      expect(() => parser.parseModule(), throwsA(anything));
    });
  });

  group('Module Parser - Remote Goal', () {
    test('parser parses static remote goal', () {
      final source = '''
boot :- true | math # factorial(5, R).
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final program = parser.parseModule();

      expect(program.procedures.length, 1);
      final clause = program.procedures[0].clauses[0];
      expect(clause.body, isNotNull);
      expect(clause.body!.length, 1);

      final goal = clause.body![0];
      expect(goal, isA<RemoteGoal>());

      final remote = goal as RemoteGoal;
      expect(remote.staticModuleName, 'math');
      expect(remote.goal.functor, 'factorial');
      expect(remote.goal.arity, 2);
    });

    // The module of a cross-module call is a child directory or module file
    // of the caller's directory (TGLP modules.tex, "Cross-module type
    // checking"); a module value is run with run/2 or run/3 (GLP-Spec
    // appendix-guards.tex, "Dynamic activation"), and the dynamic dispatch
    // that took a variable is gone (TGLP modules.tex, Implementation).
    Matcher refusesVariableModule(String shown) => throwsA(predicate(
        (e) =>
            e is CompileError &&
            e.message.contains('names its module') &&
            e.message.contains('"$shown # ..."'),
        'a CompileError refusing the variable module $shown'));

    test('parser refuses a remote goal whose module is a writer', () {
      final parser = Parser(Lexer('''
call_module(M, R) :- true | M # foo(R).
''').tokenize());
      expect(() => parser.parseModule(), refusesVariableModule('M'));
    });

    test('parser refuses a remote goal whose module is a reader', () {
      final parser = Parser(Lexer('''
call_module(M, R) :- true | M? # foo(R).
''').tokenize());
      expect(() => parser.parseModule(), refusesVariableModule('M?'));
    });

    test('parser refuses a variable module after a named one', () {
      final parser = Parser(Lexer('''
call_module(M, R) :- true | math # M? # foo(R).
''').tokenize());
      expect(() => parser.parseModule(), refusesVariableModule('M?'));
    });

    test('parser parses chained remote goals', () {
      final source = '''
boot :- true |
    math # factorial(5, F),
    io # print(F?).
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final program = parser.parseModule();

      final clause = program.procedures[0].clauses[0];
      expect(clause.body!.length, 2);
      expect(clause.body![0], isA<RemoteGoal>());
      expect(clause.body![1], isA<RemoteGoal>());
    });

    test('parser rejects module with arguments', () {
      final source = '''
boot :- true | foo(x) # bar.
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);

      expect(() => parser.parseModule(), throwsA(anything));
    });
  });

  group('Module Parser - Complete Module', () {
    test('parser parses complete module file with exported procedure', () {
      final source = '''
exported procedure factorial(Integer?, Integer).
factorial(0, 1).
factorial(N, F) :-
    N? > 0 |
    N1 := N? - 1,
    factorial(N1?, F1),
    F := N? * F1?.

exported procedure gcd(Integer?, Integer?, Integer).
gcd(A, 0, A?).
gcd(A, B, G) :-
    B? > 0 |
    R := A? mod B?,
    gcd(B?, R?, G).
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final module = parser.parseModule();

      expect(module.exportedSignatures, {'factorial/2', 'gcd/3'});
      expect(module.procedures.length, 2);
      expect(module.procedures[0].name, 'factorial');
      expect(module.procedures[1].name, 'gcd');
    });

    test('parser handles module without declarations', () {
      final source = '''
foo.
bar(X) :- baz(X?).
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final module = parser.parseModule();

      // A module has no in-source name (-module removed); the loader/linker
      // assigns it from the file/directory path.
      expect(module.procDeclarations, isEmpty);
      expect(module.procedures.length, 2);
    });

    test('a module directive is refused: -module( is no part of GLP, a module being a .glp file (TGLP, Modules), and the one reader refuses it (GLP #11 Cowork, Code_inbox 2026-11-03 16:40 UTC, item 6; until 2026-11-05 a second reader, parse(), skipped it)', () {
      final source = '''
-module(math).

foo.
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      expect(() => parser.parseModule(), throwsA(isA<CompileError>()));
    });
  });

  group('Module Parser - Procedure Declarations', () {
    test('parser parses nullary procedure without parentheses', () {
      final source = '''
procedure play_introduction.
play_introduction :- true | print("Hello").
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final module = parser.parseModule();

      expect(module.procDeclarations.length, 1);
      expect(module.procDeclarations[0].name, 'play_introduction');
      expect(module.procDeclarations[0].argTypes.length, 0);
    });

    test('parser parses nullary procedure with empty parentheses', () {
      final source = '''
procedure play_introduction().
play_introduction :- true | print("Hello").
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final module = parser.parseModule();

      expect(module.procDeclarations.length, 1);
      expect(module.procDeclarations[0].name, 'play_introduction');
      expect(module.procDeclarations[0].argTypes.length, 0);
    });

    test('parser parses procedure with arguments', () {
      final source = '''
procedure double(Number?, Number).
double(N, R) :- true | R := N? * 2.
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final module = parser.parseModule();

      expect(module.procDeclarations.length, 1);
      expect(module.procDeclarations[0].name, 'double');
      expect(module.procDeclarations[0].argTypes.length, 2);
    });
  });

  group('Module Parser - Remote Goal in Module', () {
    test('parser parses module with remote goals', () {
      final source = '''
exported procedure boot(Term).
boot(_Args) :-
    true |
    math # factorial(5, F),
    math # gcd(48, 18, G).
''';
      final lexer = Lexer(source);
      final tokens = lexer.tokenize();
      final parser = Parser(tokens);
      final module = parser.parseModule();

      expect(module.exportedSignatures, {'boot/1'});

      final bootClause = module.procedures[0].clauses[0];
      expect(bootClause.body!.length, 2);
      expect(bootClause.body![0], isA<RemoteGoal>());
      expect(bootClause.body![1], isA<RemoteGoal>());
    });
  });
}
