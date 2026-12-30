// glp_runtime/test/vglp/canonical_test.dart
//
// The canonical compilation of a vGLP program in the paper's syntax, in both
// modes.
// Spec: vGLP at c994328 --- sections/vglp.tex, Definition "Guarded Clause,
// Volitional Procedure, Interactive Type, Interactive Term, Ordinary Clause,
// Procedure, vGLP Program"; sections/elicitation.tex, Definition "Canonical
// Compilation".  vGLP's code task of 2026-10-01, Part 1, tests (ii) and (iii),
// with their texts following the task of 2026-10-02 00:13 UTC, items B' and F,
// and vGLP #5 Cowork's of 2026-10-03 08:16 UTC, item 1: (_) and the handle
// are out of the language (Udi, 2026-10-03, as vGLP reports it).
//
// (ii) A reader-mode question and a writer-mode one compile to their asking
//     clauses, which send ask(T, t(X)) on the ask stream, and to their
//     clauses with the ask stream and nothing else added; every procedure
//     that reaches a question carries an ask stream, the body's merged into
//     the head's.  The anonymous variable as the interactive term is refused
//     in either mode.
// F   The ask streams: which procedures reach a question, the merges, and the
//     types the compilation adds.
// (iii) Each .vglp source in the tree, asked what it is: one in the old
//     syntax is not in the paper's, and keeps its old compilation; one
//     declaring a volitional procedure is in the paper's.

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/compiler/ast.dart' show UnderscoreTerm;
import 'package:glp_runtime/compiler/error.dart';
import 'package:glp_runtime/compiler/lexer.dart';
import 'package:glp_runtime/compiler/parser.dart';
import 'package:glp_runtime/compiler/token.dart';
import 'package:glp_runtime/vglp/canonical.dart';
import 'package:glp_runtime/vglp/program_compilation.dart'
    show compiledHeader, compileVglpSource;

const _programs = '../programs';

String _vglp(String dir, String name) =>
    File('$_programs/tests/vglp/$dir/$name.vglp').readAsStringSync();

/// The procedures that reach a question of the modules [sources], each N's
/// source by N, as the compilation reads them ([reachingSignatures]).  A
/// module not among them has no vGLP source.
ReachingReader _reachingOf(Map<String, String> sources) => (module) {
      final text = sources[module];
      return text == null ? null : reachingSignatures(text);
    };

/// The .vglp sources under [dir], walked one directory at a time.  Not the
/// fixtures other tests write under programs/ and remove, `<stem>_<pid>_<time>/`,
/// which run beside this one: a recursive listing that meets one as it is
/// removed throws, and failed the load of this file (2026-10-02, beside
/// load_test.dart's vglp_load_fixture_*).  A directory gone before it is
/// listed is skipped for the same reason.
List<File> _vglpSources(Directory dir) {
  final found = <File>[];
  List<FileSystemEntity> entries;
  try {
    entries = dir.listSync(followLinks: false);
  } on FileSystemException {
    return found;
  }
  for (final e in entries) {
    final name = e.path.split(Platform.pathSeparator).last;
    if (e is Directory) {
      if (RegExp(r'_\d+_\d+$').hasMatch(name)) continue;
      found.addAll(_vglpSources(e));
    } else if (e is File && name.endsWith('.vglp')) {
      found.add(e);
    }
  }
  return found;
}

/// Whether [text] holds a volition guard, the old Definition's ("Guarded
/// Clause, Volition-Guarded Clause, Volition Guard, ..."): an item --- a
/// declaration, a definition or a clause --- beginning with `*`, bare or
/// `*(...)`, before the clause it guards.  Read off the tokens, since the
/// parser does not read every old source (CSSN's two, with guard negation,
/// which is not GLP syntax), its widget declarations set aside first, GLP's
/// lexer having no token =::= (programs/apps/gsg/self.vglp and
/// programs/apps/gsn/self.vglp, `Approval =::= approval_sentence.`).
bool _holdsVolitionGuard(String text) {
  final stripped =
      text.contains('=::=') ? extractWidgetDeclarations(text).stripped : text;
  final tokens = Lexer(stripped).tokenize();
  var depth = 0;
  var start = true;
  for (final t in tokens) {
    if (start && t.type == TokenType.STAR) return true;
    start = false;
    switch (t.type) {
      case TokenType.LPAREN:
      case TokenType.LBRACKET:
        depth++;
      case TokenType.RPAREN:
      case TokenType.RBRACKET:
        depth--;
      case TokenType.DOT:
        if (depth == 0) start = true;
      default:
        break;
    }
  }
  return false;
}

/// Whether [text], its widget declarations set aside, declares a volitional
/// procedure, `procedure (T)*p(...)` (vGLP, Definition "Guarded Clause,
/// Volitional Procedure, ..."), as the parser's vGLP mode reads it.
bool _declaresVolitionalProcedure(String text) {
  final stripped =
      text.contains('=::=') ? extractWidgetDeclarations(text).stripped : text;
  return Parser(Lexer(stripped).tokenize(), vglp: true)
      .parseModule()
      .volitionalDeclarations
      .isNotEmpty;
}

void main() {
  group('(ii) a reader-mode question and a writer-mode one', () {
    late String q;
    setUp(() => q = compileCanonical(_vglp('fragments', 'questions')).source);

    test('a reader-mode question, (Stream(Request)?), sends its ask with the '
        'writer of its interactive variable, and the asked goal gets the '
        'reader', () {
      expect(
          q,
          contains("agent(S1, S2, S3?, [ask('Stream(Request)?', "
              'stream_request_r(X)) | D?]) :- agent1(S1?, S2?, S3, X?, D).'));
      expect(
          q,
          contains('exported procedure agent(Peer?, Stream(Msg)?, '
              'Stream(String), Stream(Ask(Question))).'));
      expect(
          q,
          contains('procedure agent1(Peer?, Stream(Msg)?, Stream(String), '
              'Stream(Request)?, Stream(Ask(Question))).'));
      expect(
          q,
          contains('agent1(Id, NetIn, Outs?, Reqs, D?) :- '
              'serve(Reqs?, Id?, NetIn?, Outs, D).'));
    });

    test('a writer-mode question, (Card), sends its ask with the reader, and '
        'the asked goal gets the writer', () {
      expect(
          q,
          contains("respond_coldcall(S1, S2?, [ask('Card', card_w(X?)) | "
              'D?]) :- respond_coldcall1(S1?, S2, X, D).'));
      expect(
          q,
          contains('procedure respond_coldcall1(Offer?, Response, Card, '
              'Stream(Ask(Question))).'));
      expect(
          q,
          contains('respond_coldcall1(offer(From), Resp?, card(From?, Answer), '
              '[]) :- ground(From?) | decide(Answer?, From?, Resp).'));
    });

    test('serve, ordinary GLP, reaches a question: its message clause, which '
        'reads no request, merges its two calls\' ask streams into its own, '
        'and a clause that calls none carries []', () {
      expect(
          q,
          contains('procedure serve(Stream(Request)?, Peer?, Stream(Msg)?, '
              'Stream(String), Stream(Ask(Question))).'));
      expect(
          q,
          contains('serve(Reqs, Id, [msg(Id1, friend_request(From, Resp?)) | '
              'NetIn], Outs?, D?) :- (Id? =?= Id1?), ground(From?) | '
              'respond_coldcall(offer(From?), Resp, D1), '
              'serve(Reqs?, Id?, NetIn?, Outs, D2), merge(D1?, D2?, D).'));
      expect(q, contains('serve([quit | _], _, _, [], []).'));
      expect(q, isNot(contains('close(')));
      expect(q, isNot(contains('withdraw')));
    });

    test('a procedure that reaches no question is unchanged', () {
      expect(q, contains('procedure decide(YesNo?, Peer?, Response).'));
      expect(q, contains('decide(yes, From, accept(From?)).'));
      expect(q, contains('decide(no, From, refuse(From?)).'));
    });

    test('the types the compilation adds: the questions, one functor per '
        'moded interactive type wrapping it as written, and, with no '
        'dispatcher\'s generic source to define it, one ask/2 over their '
        'union; no handle', () {
      expect(
          q,
          contains('Question ::= stream_request_r(Stream(Request)?) ; '
              'card_w(Card).'));
      expect(q, contains('Ask(Q) ::= ask(Constant, Q).'));
      expect(q, isNot(contains('Handle')));
    });

    test('no construct goal, and no "true |" in an asking clause', () {
      expect(q, isNot(contains('construct(')));
      expect(q, isNot(contains(':- true |')));
      expect(q, startsWith(compiledHeader));
    });
  });

  group('the paper\'s syntax', () {
    String compile(String s) => compileCanonical(s).source;

    test('the interactive type is named as written, its arguments and mode '
        'included', () {
      final s = compile('''
Peer ::= Constant.
Msg ::= msg(Peer, String).
procedure (Stream(String)?)*chat(Peer?, Stream(Msg)).
(Ms)*chat(Peer, Out?) :- ground(Peer?) |
    send_all(Peer?, Ms?, Out).

procedure send_all(Peer?, Stream(String)?, Stream(Msg)).
send_all(Peer, [M|Ms], [msg(Peer?, M?)|Out?]) :-
    ground(Peer?) | send_all(Peer?, Ms?, Out).
send_all(_, [], []).
''');
      expect(
          s,
          contains("chat(S1, S2?, [ask('Stream(String)?', "
              'stream_string_r(X)) | D?]) :- chat1(S1?, S2, X?, D).'));
      expect(
          s,
          contains('procedure chat1(Peer?, Stream(Msg), Stream(String)?, '
              'Stream(Ask(Question))).'));
      expect(s, contains('chat1(Peer, Out?, Ms, []) :- ground(Peer?) | '
          'send_all(Peer?, Ms?, Out).'));
      expect(s,
          contains('Question ::= stream_string_r(Stream(String)?).'));
      expect(s, contains('Ask(Q) ::= ask(Constant, Q).'));
    });

    test('a nullary volitional procedure, and exported, and a parameter '
        'list', () {
      final s = compile('''
T ::= t.
Box(X) ::= box(X).
exported procedure (T?)*go.
(t)*go.
procedure(X) (Box(X)?)*take(X).
(box(V))*take(V?).
''');
      // The questions take the parameter an interactive type names, and every
      // declaration with an ask stream takes it with them.
      expect(s,
          contains('exported procedure(X) go(Stream(Ask(Question(X)))).'));
      expect(s, contains("go([ask('T?', t_r(X)) | D?]) :- go1(X?, D)."));
      expect(s, contains('procedure(X) go1(T?, Stream(Ask(Question(X)))).'));
      expect(s, contains('go1(t, []).'));
      expect(s, contains('procedure(X) take(X, Stream(Ask(Question(X)))).'));
      expect(s,
          contains('procedure(X) take1(X, Box(X)?, '
              'Stream(Ask(Question(X)))).'));
      expect(
          s,
          contains("take(S1?, [ask('Box(X)?', box_x_r(X)) | D?]) :- "
              'take1(S1, X?, D).'));
      expect(s, contains('Question(X) ::= t_r(T?) ; box_x_r(Box(X)?).'));
      expect(s, contains('Ask(Q) ::= ask(Constant, Q).'));
    });

    test('the (n+1)-ary procedure\'s name is fresh against the program\'s', () {
      final c = compileCanonical('''
T ::= t.
procedure (T?)*ask(Integer?).
(t)*ask(N) :- ground(N?) | ask1(N?).
procedure ask1(Integer?).
ask1(_).
''');
      expect(c.volitional.single.guardedName, 'ask1_1');
      expect(
          c.source,
          contains("ask(S1, [ask('T?', t_r(X)) | D?]) :- "
              'ask1_1(S1?, X?, D).'));
      expect(c.source,
          contains('ask1_1(N, t, []) :- ground(N?) | ask1(N?).'));
      expect(c.source, contains('procedure ask1(Integer?).'));
    });

    test('_? at a produced head position is emitted _?, TGLP\'s anonymous '
        'output, in a clause of a volitional procedure and in an ordinary '
        'one', () {
      final c = compileCanonical('''
T ::= t.
procedure (T?)*p(Integer?, Integer).
(t)*p(_, _?).
procedure q(Integer?, Integer).
q(_, _?).
''');
      expect(c.source, contains('p1(_, _?, t, []).'));
      expect(c.source, contains('q(_, _?).'));
      for (final name in ['p1', 'q']) {
        final head = c.module.procedures
            .firstWhere((p) => p.name == name)
            .clauses
            .single
            .head;
        expect(head.args[0],
            isA<UnderscoreTerm>().having((u) => u.isReader, 'isReader', isFalse),
            reason: name);
        expect(head.args[1],
            isA<UnderscoreTerm>().having((u) => u.isReader, 'isReader', isTrue),
            reason: name);
      }
    });

    group('the anonymous variable as the interactive term is refused, in '
        'either mode, with the reason', () {
      // "the interactive term A is a term of type T, possibly a variable but
      // not the anonymous variable" (Definition "Guarded Clause, ..." at
      // c994328); an anonymous variable is any variable whose name begins
      // with _ (GLP-Spec, Remark "Anonymous Variables"), so _Name is refused
      // as _ is.  vGLP #5 Cowork 2026-10-03 08:16 UTC, item 1: c641358a's
      // writer-mode refusal widened to both modes, and 80953e04's treatment of
      // _Name as the anonymous variable made the same refusal.
      Matcher refusal(String clause, String mode, int line) =>
          throwsA(isA<CompileError>()
              .having(
                  (e) => e.message,
                  'message',
                  allOf(
                      contains('The clause $clause '),
                      contains('is in $mode mode'),
                      contains('the interactive term is not the anonymous '
                          'variable (vGLP, Definition "Guarded Clause, '
                          'Volitional Procedure, ...")')))
              .having((e) => e.line, 'line', line));

      const reader = '''
YesNo ::= yes ; no.
procedure (YesNo?)*ask(Integer?, Integer).
(yes)*ask(N, N?).
''';
      const writer = '''
YesNo ::= yes ; no.
Note ::= note(YesNo, YesNo?).
procedure (Note)*tell(YesNo?, YesNo).
(note(A?, B))*tell(A, B?).
''';

      test('in reader mode, (_)', () {
        expect(() => compile('$reader(_)*ask(_, 0).\n'),
            refusal('(_)*ask(_, 0)', 'reader', 4));
      });

      test('in reader mode, (_?)', () {
        expect(() => compile('$reader(_?)*ask(_, 0).\n'),
            refusal('(_?)*ask(_, 0)', 'reader', 4));
      });

      test('in reader mode, (_Name)', () {
        expect(() => compile('$reader(_Answer)*ask(_, 0).\n'),
            refusal('(_Answer)*ask(_, 0)', 'reader', 4));
      });

      test('in reader mode, (_Name?)', () {
        expect(() => compile('$reader(_Answer?)*ask(_, 0).\n'),
            refusal('(_Answer?)*ask(_, 0)', 'reader', 4));
      });

      test('in reader mode, a (_) unit clause, a (_) clause whose body is '
          'true, and one whose head passes a pair', () {
        expect(() => compile('''
T ::= t.
procedure (T?)*p(Integer?).
(_)*p(0).
'''), refusal('(_)*p(0)', 'reader', 3));
        expect(() => compile('''
T ::= t.
procedure (T?)*p(Integer?).
(t)*p(1).
(_)*p(N) :- N? > 0 | true.
'''), refusal('(_)*p(N)', 'reader', 4));
        expect(() => compile('''
T ::= t.
procedure (T?)*p(Integer?, Integer).
(_)*p(A, A?).
'''), refusal('(_)*p(A, A?)', 'reader', 3));
      });

      test('in writer mode, (_)', () {
        expect(() => compile('$writer(_)*tell(no, yes).\n'),
            refusal('(_)*tell(no, yes)', 'writer', 5));
      });

      test('in writer mode, (_?)', () {
        expect(() => compile('$writer(_?)*tell(no, yes).\n'),
            refusal('(_?)*tell(no, yes)', 'writer', 5));
      });

      test('in writer mode, (_Name)', () {
        expect(() => compile('$writer(_Note)*tell(no, yes).\n'),
            refusal('(_Note)*tell(no, yes)', 'writer', 5));
      });

      test('in writer mode, (_Name?)', () {
        expect(() => compile('$writer(_Note?)*tell(no, yes).\n'),
            refusal('(_Note?)*tell(no, yes)', 'writer', 5));
      });

      test('a nullary procedure\'s (_) clause is named too, in either mode',
          () {
        expect(() => compile('''
YesNo ::= yes ; no.
Note ::= note(YesNo?).
procedure (Note)*tell.
(note(_))*tell.
(_)*tell :- true | true.
'''), refusal('(_)*tell', 'writer', 5));
        expect(() => compile('''
Note ::= note.
procedure (Note?)*hear.
(_)*hear.
'''), refusal('(_)*hear', 'reader', 3));
      });

      test('the anonymous variable inside the interactive term is not the '
          'interactive term, and is not refused: the clause drops the reader '
          'of a question inside its output', () {
        // "A reader the program drops leaves its construct on screen, showing
        // what the program writes into it" (sections/elicitation.tex, the
        // paragraph before Definition "Canonical Compilation").
        final s = compile('''
Peer ::= Constant.
YesNo ::= yes ; no.
Card ::= card(Peer, YesNo?).
procedure (Card)*show(Peer?).
(card(P?, _))*show(P).
''');
        expect(s, contains('show1(P, card(P?, _), []).'));
      });
    });

    group('is refused', () {
      void refused(String source, String why) => expect(
          () => compileCanonical(source),
          throwsA(isA<CompileError>()
              .having((e) => e.message, 'message', contains(why))));

      test('mixed with the old syntax', () {
        refused('''
T ::= t.
procedure (T?)*p(Integer?).
(t)*p(_).
procedure q(Integer?).
*(X) q(X) :- true | true.
''', 'not both');
      });

      test('a clause (A)*p of no procedure declared with an interactive type',
          () {
        refused('''
T ::= t.
procedure p(Integer?, T?).
(t)*p(_).
''', 'of no procedure declared');
      });

      test('a clause of a volitional procedure written without its '
          'interactive term', () {
        refused('''
T ::= t.
procedure (T?)*p(Integer?).
(t)*p(0).
p(1, t).
''', 'with its interactive term');
      });

      test('a volitional procedure also declared without its interactive type',
          () {
        refused('''
T ::= t.
procedure (T?)*p(Integer?).
(t)*p(_).
procedure p(Integer?).
p(_).
''', 'also declared or defined without one');
      });

      test('a call of a volitional procedure with n+1 arguments', () {
        refused('''
T ::= t.
procedure (T?)*p(Integer?).
(t)*p(_).
procedure q(T?).
q(X) :- p(0, X?).
''', 'until it is asked');
      });
    });
  });

  group('F: the ask streams', () {
    test('a procedure reaches a question if it is volitional or a clause of '
        'it calls one that does, the least fixpoint; one that does not is '
        'unchanged', () {
      final c = compileCanonical('''
T ::= t.
procedure (T?)*q(Integer?).
(t)*q(_).
procedure r(Integer?).
r(N) :- q(N?).
procedure p(Integer?).
p(N) :- r(N?).
p(0).
procedure s(Integer?).
s(N) :- s1(N?).
procedure s1(Integer?).
s1(_).
''');
      expect(c.reaching, {'q/1', 'r/1', 'p/1'});
      expect(c.source,
          contains('procedure p(Integer?, Stream(Ask(Question))).'));
      expect(c.source, contains('p(N, D?) :- r(N?, D).'));
      expect(c.source, contains('p(0, []).'));
      expect(c.source,
          contains('procedure r(Integer?, Stream(Ask(Question))).'));
      expect(c.source, contains('r(N, D?) :- q(N?, D).'));
      expect(c.source, contains('procedure s(Integer?).'));
      expect(c.source, contains('s(N) :- s1(N?).'));
      expect(c.source, contains('s1(_).'));
    });

    test('mutual recursion reaches through the cycle', () {
      final c = compileCanonical('''
T ::= t.
procedure (T?)*q(Integer?).
(t)*q(_).
procedure a(Integer?).
a(N) :- b(N?).
procedure b(Integer?).
b(0) :- q(0).
b(N) :- N? > 0 | a(N?).
''');
      expect(c.reaching, {'q/1', 'a/1', 'b/1'});
      expect(c.source, contains('b(0, D?) :- q(0, D).'));
      expect(c.source, contains('b(N, D?) :- (N? > 0) | a(N?, D).'));
    });

    test('one call is given D, two are merged into it, three by a chain of '
        'merges, and the names are fresh in the clause', () {
      final c = compileCanonical('''
T ::= t.
procedure (T?)*q(Integer?).
(t)*q(_).
procedure m(Integer?, Integer?).
m(A, D) :- q(A?), q(D?), q(0).
m(1, B) :- q(B?), q(1).
m(2, B) :- q(B?).
m(0, _).
''');
      expect(
          c.source,
          contains('m(A, D, D1?) :- q(A?, D2), q(D?, D3), q(0, D4), '
              'merge(D2?, D3?, D5), merge(D5?, D4?, D1).'));
      expect(c.source,
          contains('m(1, B, D?) :- q(B?, D1), q(1, D2), merge(D1?, D2?, D).'));
      expect(c.source, contains('m(2, B, D?) :- q(B?, D).'));
      expect(c.source, contains('m(0, _, []).'));
    });

    test('a remote call calls no procedure of the program and is not given '
        'an ask stream, though it names one that reaches a question', () {
      final c = compileCanonical('''
T ::= t.
procedure (T?)*q(Integer?).
(t)*q(_).
procedure p(Integer?).
p(N) :- lib # q(N?).
''');
      expect(c.reaching, {'q/1'});
      expect(c.source, contains('p(N) :- lib # q(N?).'));
    });

    test('an interactive type shared by two procedures is one alternative of '
        'the questions\' union', () {
      final s = compileCanonical('''
T ::= t.
procedure (T?)*p(Integer?).
(t)*p(_).
procedure (T?)*q(Integer?).
(t)*q(_).
''').source;
      expect(s, contains('Question ::= t_r(T?).'));
      expect(s, contains('Ask(Q) ::= ask(Constant, Q).'));
    });

    test('the types it adds are named fresh against the program\'s', () {
      final c = compileCanonical('''
Ask ::= a.
Handle ::= h.
Question ::= q.
procedure (Ask?)*p(Handle?).
(a)*p(_).
''');
      expect(c.askType, 'Ask_1');
      expect(c.questionType, 'Question_1');
      expect(c.source, contains('Question_1 ::= ask_r(Ask?).'));
      expect(c.source, contains('Ask_1(Q) ::= ask(Constant, Q).'));
      expect(c.source,
          contains('procedure p1(Handle?, Ask?, Stream(Ask_1(Question_1))).'));
      // The program's Handle is its own; the compilation adds none.
      expect(c.source, isNot(contains('Handle_1')));
    });

    test('an exported procedure that reaches a question keeps exported, and its '
        'ask stream is the last argument', () {
      final s = compileCanonical('''
T ::= t.
procedure (T?)*q(Integer?).
(t)*q(_).
exported procedure go(Integer?).
go(N) :- q(N?).
''').source;
      expect(s,
          contains('exported procedure go(Integer?, Stream(Ask(Question))).'));
      expect(s, contains('go(N, D?) :- q(N?, D).'));
    });
  });

  group('a procedure that reaches a question is imported as any procedure '
      'is, with its ask stream added (vGLP at a89a751, sections/parts/'
      'canonical-compilation.tex; vGLP\'s task of 2026-10-15 18:28 UTC)', () {
    // "A procedure that reaches a question is exported, imported and shared
    // as any procedure is, with its ask stream added, so the questions of a
    // program are those of all its modules."  The one-module rule of
    // 2026-10-13 00:43 UTC, under which the compiler refused such an import,
    // is lifted: the import of a volitional procedure is the import of its
    // asking clause, the import of an ordinary procedure that reaches a
    // question has its ask stream added, and each call of either is given a
    // fresh ask stream, merged as a call within the module is; an import of a
    // procedure that reaches none compiles as in GLP.
    const types = '''
Peer     ::= Constant.
YesNo    ::= yes ; no.
Offer    ::= offer(Peer).
Response ::= accept(Peer) ; refuse(Peer).
Card     ::= card(Peer, YesNo?).
''';
    // N: respond is volitional; offer_from, ordinary, reaches a question
    // through it; echo reaches none.
    const responder = '''
$types
exported procedure (Card)*respond(Offer?, Response).
(card(From?, Answer))*respond(offer(From), Resp?) :-
    ground(From?) | decide(Answer?, From?, Resp).
procedure decide(YesNo?, Peer?, Response).
decide(yes, From, accept(From?)).
decide(no, From, refuse(From?)).

exported procedure offer_from(Peer?, Response).
offer_from(P, R?) :- ground(P?) | respond(offer(P?), R).

exported procedure echo(Peer?, Peer).
echo(P, P?).
''';
    final reaching = _reachingOf({'responder': responder});

    test('the procedures of N that reach a question, read off its source, by '
        'their source signatures and those of their compiled procedures', () {
      final r = reachingSignatures(responder)!;
      expect(r['respond/2'], 'respond/2');
      expect(r['respond/3'], 'respond/2');
      expect(r['respond1/4'], 'respond/2');
      expect(r['offer_from/2'], 'offer_from/2');
      expect(r['offer_from/3'], 'offer_from/2');
      expect(r.containsKey('echo/2'), isFalse);
      expect(r.containsKey('decide/3'), isFalse);
      expect(reachingSignatures('procedure p(Integer?).\np(_).\n'), isNull);
    });

    test('a procedure of N reaches a question through the procedures N '
        'imports, read off the sources of the modules they are of', () {
      // relay imports offer_from from responder, and so reaches one; an
      // ordinary source, it is in neither syntax.
      const relay = '''
$types
imported procedure responder#offer_from(Peer?, Response).
exported procedure relay(Peer?, Response).
relay(P, R?) :- ground(P?) | responder # offer_from(P?, R).
exported procedure idle(Peer?, Peer).
idle(P, P?).
''';
      final r = reachingSignatures(relay, reachingOf: reaching)!;
      expect(r['relay/2'], 'relay/2');
      expect(r['relay/3'], 'relay/2');
      expect(r.containsKey('idle/2'), isFalse);
      expect(reachingSignatures(relay), isNull);
    });

    test('an import of a volitional procedure is the import of its asking '
        'clause, and its call is given an ask stream, with or without N\'s '
        'source; its interactive type is a question of the importer', () {
      const home = '''
$types
imported procedure (Card)*responder#respond(Offer?, Response).
exported procedure befriend(Peer?, Response).
befriend(P, R?) :- ground(P?) | responder # respond(offer(P?), R).
''';
      for (final s in [
        compileCanonical(home).source,
        compileCanonical(home, reachingOf: reaching).source,
      ]) {
        expect(
            s,
            contains('imported procedure responder#respond(Offer?, Response, '
                'Stream(Ask(Question))).'));
        expect(
            s,
            contains('exported procedure befriend(Peer?, Response, '
                'Stream(Ask(Question))).'));
        expect(
            s,
            contains('befriend(P, R?, D?) :- ground(P?) | '
                'responder # respond(offer(P?), R, D).'));
        expect(s, contains('Question ::= card_w(Card).'));
      }
    });

    test('an import of an ordinary procedure that reaches a question has its '
        'ask stream added, and its calls, merged with the module\'s own', () {
      final s = compileCanonical('''
$types
procedure (YesNo?)*ok(Peer?).
(yes)*ok(_).
imported procedure responder#offer_from(Peer?, Response).
exported procedure befriend(Peer?, Response).
befriend(P, R?) :- ground(P?) | ok(P?), responder # offer_from(P?, R).
''', reachingOf: reaching).source;
      expect(
          s,
          contains('imported procedure responder#offer_from(Peer?, Response, '
              'Stream(Ask(Question))).'));
      expect(
          s,
          contains('befriend(P, R?, D?) :- ground(P?) | ok(P?, D1), '
              'responder # offer_from(P?, R, D2), merge(D1?, D2?, D).'));
    });

    test('a call of a volitional procedure the source imports holds a writer '
        'at each output position', () {
      expect(
          () => compileCanonical('''
$types
imported procedure (Card)*responder#respond(Offer?, Response).
exported procedure befriend(Peer?, Response?).
befriend(P, R) :- ground(P?) | responder # respond(offer(P?), R?).
'''),
          throwsA(isA<CompileError>().having((e) => e.message, 'message',
              allOf(contains('responder#respond/2'),
                  contains('which is not a writer')))));
    });

    test('an import of a procedure that reaches no question compiles as in '
        'GLP: its declaration and its calls unchanged, and no question', () {
      final s = compileCanonical('''
$types
procedure (YesNo?)*ok(Peer?).
(yes)*ok(_).
imported procedure responder#echo(Peer?, Peer).
imported procedure lib#twice(Peer?, Peer).
exported procedure go(Peer?, Peer).
go(P, Q?) :- responder # echo(P?, Q).
''', reachingOf: reaching).source;
      expect(s, contains('imported procedure responder#echo(Peer?, Peer).'));
      expect(s, contains('imported procedure lib#twice(Peer?, Peer).'));
      expect(s, contains('exported procedure go(Peer?, Peer).'));
      expect(s, contains('go(P, Q?) :- responder # echo(P?, Q).'));
    });

    group('read beside the source (compileVglpSource)', () {
      late Directory dir;
      setUp(() => dir = Directory.systemTemp.createTempSync('vglp_imports_'));
      tearDown(() => dir.deleteSync(recursive: true));
      String write(String name, String text) {
        final f = File('${dir.path}/$name')..writeAsStringSync(text);
        return f.path;
      }

      const home = '''
$types
procedure (YesNo?)*ok(Peer?).
(yes)*ok(_).
imported procedure responder#offer_from(Peer?, Response).
exported procedure befriend(Peer?, Response).
befriend(P, R?) :- ground(P?) | responder # offer_from(P?, R).
''';
      const extended = 'imported procedure responder#offer_from(Peer?, '
          'Response, Stream(Ask(Question))).';

      test('the module file N.vglp beside it, and its compiled module N.glp '
          'beside that: an import of a procedure of it that reaches a '
          'question has its ask stream added; an N.glp written by hand '
          'stands, a GLP module', () {
        write('responder.vglp', responder);
        final path = write('home.vglp', home);
        expect(compileVglpSource(home, path: path), contains(extended));
        write('responder.glp', compileVglpSource(responder));
        expect(compileVglpSource(home, path: path), contains(extended));
        write('responder.glp', '%% written by hand\n');
        expect(compileVglpSource(home, path: path),
            contains('imported procedure responder#offer_from(Peer?, '
                'Response).'));
      });

      test('a source in neither syntax that imports a procedure reaching a '
          'question reaches one, and is compiled by the canonical '
          'compilation', () {
        write('responder.vglp', responder);
        const plain = '''
$types
imported procedure responder#offer_from(Peer?, Response).
exported procedure befriend(Peer?, Response).
befriend(P, R?) :- ground(P?) | responder # offer_from(P?, R).
''';
        final s = compileVglpSource(plain, path: write('home.vglp', plain));
        expect(s, startsWith(compiledHeader));
        expect(s, contains(extended));
        expect(s, contains('befriend(P, R?, D?) :- ground(P?) | '
            'responder # offer_from(P?, R, D).'));
      });
    });
  });

  group('(iii) the old syntax is refused', () {
    final sources = _vglpSources(Directory(_programs));

    // Each source in the tree is asked what it is, and none is named or
    // counted here (GLP #3 Cowork, 2026-10-10 07:48 UTC, "00:45. Q2").  Until
    // 2026-10-10 the test counted nine old sources and named the two new
    // ones, and went red when sGLP's two sources in the paper's syntax
    // joined the tree (f264ccc6).
    test('each source in the tree is asked what it is: one holding a '
        'volition guard is not in the paper\'s syntax, one declaring a '
        'volitional procedure is', () {
      expect(sources, isNotEmpty);
      for (final f in sources) {
        final text = f.readAsStringSync();
        final old = _holdsVolitionGuard(text);
        // A source holding a volition guard is in the old syntax; one
        // declaring a volitional procedure is in the paper's.  A source may
        // be neither and still a vGLP module: "the questions of a program are
        // those of all its modules" (vGLP a89a751, canonical-compilation.tex),
        // so a module may ask questions it does not declare ---
        // tests/linker_tree/agents/parent.vglp, IGLP's linker fixture, asks
        // the questions of its self.vglp.
        final paper = !old && _declaresVolitionalProcedure(text);
        expect(isPaperSyntaxSource(text), paper, reason: f.path);
      }
    });

    // Until 2026-10-12 the old source was the one named responder.vglp,
    // IGLP's one-clause fixture, which is now in the paper's syntax (GLP,
    // 2026-10-11 12:59 UTC, "03:24"); each old source is now found by what
    // it is, as above.
    // Until 2026-10-31 an old source compiled by the old compilation where
    // the generic mediator was there to compile against, and was refused
    // where it was not; the old compilation is deleted (vGLP #22's task,
    // Code_inbox 2026-10-31 15:20 UTC), and an old source is refused always,
    // the one written here and any in the tree.
    test('an old source is refused, not compiled by the canonical '
        'compilation', () {
      const old = '''
Decision ::= yes ; no.
procedure respond(Constant?, Decision).
*(Answer=yes, From?)
respond(From, Answer?) :- ground(From?) | true.
''';
      expect(_holdsVolitionGuard(old), isTrue);
      expect(isPaperSyntaxSource(old), isFalse);
      expect(() => compileVglpSource(old), throwsA(isA<StateError>()));
      for (final f in sources) {
        final text = f.readAsStringSync();
        if (!_holdsVolitionGuard(text)) continue;
        expect(() => compileVglpSource(text), throwsA(isA<StateError>()),
            reason: f.path);
      }
    });
  });

  group('a clause of a volitional procedure reads an argument at an input '
      'position only if every later clause reads it too', () {
    // "A clause of a volitional procedure reads an argument at an input
    // position, by a non-variable term at that position in its head or by a
    // guard on it, only if every later clause of the procedure reads it too"
    // (vGLP 901f7d2, Definition "Volitional Procedure, Interactive Type,
    // Interactive Term, Ordinary Clause, vGLP Program"); the paragraph after
    // Definition "Canonical Compilation" says why.  vGLP #9 Cowork's task of
    // 2026-10-12 19:24 UTC, item 4.
    const head = '''
YesNo ::= yes ; no.
procedure (YesNo?)*ask(Integer?, YesNo).
''';
    Matcher refusal(String clause, String later, int line) =>
        throwsA(isA<CompileError>()
            .having(
                (e) => e.message,
                'message',
                allOf(
                    contains('The clause $clause of the volitional procedure '
                        'ask/2, at line ${line - 1}, reads its argument at '
                        'input position 1, and the later clause $later, at '
                        'line $line, does not'),
                    contains('only if every later clause of the procedure '
                        'reads it too (vGLP, Definition "Clause of a '
                        'Volitional Procedure, Interactive Term")')))
            .having((e) => e.line, 'line', line));

    test('a first clause reading by a head term, a second not: refused', () {
      expect(
          () => compileCanonical('$head(A)*ask(0, A?).\n(A)*ask(_, A?).\n'),
          refusal('(A)*ask(0, A?)', '(A)*ask(_, A?)', 4));
    });

    test('the second clause reading it too: accepted', () {
      final c = compileCanonical('$head(A)*ask(0, A?).\n(A)*ask(1, A?).\n');
      expect(c.source, contains('ask1(0, A?, A, []).'));
      expect(c.source, contains('ask1(1, A?, A, []).'));
    });

    test('a first clause reading by a guard, a second not: refused', () {
      expect(
          () => compileCanonical(
              '$head(A)*ask(N, A?) :- N? > 0 | true.\n(A)*ask(_, A?).\n'),
          refusal('(A)*ask(N, A?)', '(A)*ask(_, A?)', 4));
    });

    test('a guard reading in the second clause reads as a head term does: '
        'accepted', () {
      compileCanonical(
          '$head(A)*ask(0, A?).\n(A)*ask(N, A?) :- N? > 0 | true.\n');
    });

    test('a clause reading none of its arguments before one that reads: '
        'accepted, as a structured responder\'s answer clause comes before '
        'its clause on the closing reader', () {
      compileCanonical('$head(A)*ask(_, A?).\n(A)*ask(0, A?).\n');
    });

    test('the interactive term and an output position are not input '
        'positions of the procedure\'s arguments: accepted', () {
      compileCanonical('$head(yes)*ask(_, yes).\n(A)*ask(_, A?).\n');
    });
  });

  group('every call of a volitional procedure holds a writer at each output '
      'position', () {
    // "every call of a volitional procedure, in a clause body or in the
    // initial goal, holds a writer at each output position" (vGLP de068b4,
    // Definition "Volitional Procedure, Interactive Type, Interactive Term,
    // Ordinary Clause, vGLP Program"); the paragraph after Definition
    // "Canonical Compilation" says why: the asking clause's head carries a
    // reader there, which only a writer of the goal matches.  vGLP's task of
    // 2026-10-12 21:35 UTC, item 1.  The initial goal is not in the source.
    const head = '''
Yes ::= yes.
Done ::= done.
procedure (Yes?)*q(Done).
(yes)*q(done).
''';
    Matcher refusal(String call, String name, String clause, int line,
            String term) =>
        throwsA(isA<CompileError>()
            .having(
                (e) => e.message,
                'message',
                allOf(
                    contains('The call $call of the volitional procedure '
                        '$name/1, in the clause $clause at line $line, holds '
                        '$term at output position 1, which is not a writer'),
                    contains('every call of a volitional procedure, in a '
                        'clause body or in the initial goal, holds a writer '
                        'at each output position (vGLP, Definition "Clause '
                        'of a Volitional Procedure, Interactive Term")')))
            .having((e) => e.line, 'line', line));

    test('(yes)*q(done). called as q(done) in a clause body: refused', () {
      expect(
          () => compileCanonical('${head}procedure main.\nmain :- q(done).\n'),
          refusal('q(done)', 'q', 'main', 6, 'done'));
    });

    test('called as q(X): accepted, X passed on as the writer', () {
      final c = compileCanonical(
          '${head}procedure main(Done?).\nmain(X?) :- q(X).\n');
      expect(c.source, contains('main(X?, D?) :- q(X, D).'));
    });

    test('called with the anonymous variable, a fresh writer: accepted', () {
      compileCanonical('${head}procedure main.\nmain :- q(_).\n');
    });

    test('called with a reader at the output position: refused', () {
      expect(
          () => compileCanonical(
              '${head}procedure main(Done).\nmain(X) :- q(X?).\n'),
          refusal('q(X?)', 'q', 'main(X)', 6, 'X?'));
    });

    test('called in a clause of a volitional procedure: refused, the clause '
        'named as written', () {
      expect(
          () => compileCanonical('''
Yes ::= yes.
Done ::= done.
procedure (Yes?)*q(Done).
(yes)*q(done).
procedure (Yes?)*r.
(yes)*r :- q(done).
'''),
          refusal('q(done)', 'q', '(yes)*r', 6, 'done'));
    });
  });
}
