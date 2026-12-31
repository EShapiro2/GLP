// glp_runtime/test/vglp/constructs_test.dart
//
// The dispatcher and the construct processes of the canonical compilation, as
// emitted.
// Spec: vGLP at db03e2d --- sections/elicitation.tex, Definition "Canonical
// Compilation" and the paragraph before it, Definition "Construct,
// Submission, Complete Widget", Definition "Widget Declaration, Default
// Widget"; sections/vglp.tex, Definition "vmaGLP Transition System".  vGLP's
// code task of 2026-10-02 00:13 UTC, Part 2, with the answers of 2026-10-01
// 23:55 UTC (E) and of 2026-10-02 08:26 UTC; the generic source's form of
// 2026-10-02 21:02 UTC (B) without the handle (vGLP #5 Cowork, 2026-10-03
// 08:16 UTC, item 2); the forming result carrying the term and the grants
// that never close (item 3, with the answers of 21:13 UTC, Q1 and Q2, from
// vGLP at 7838827, Definition "Person Channel, Person Writer, GLP with
// Persons, Grant"); the grant naming its question, input(Id, P, R), P the
// question's position in its construct (vGLP #5 Cowork, 2026-10-04 09:05
// UTC, C).  The runs are elicitation_test.

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/runtime/module_hierarchy.dart'
    show buildAncestorScope, rootScope;
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/compiler/ast.dart' show ConstTerm;
import 'package:glp_runtime/compiler/error.dart';
import 'package:glp_runtime/vglp/canonical.dart';
import 'package:glp_runtime/vglp/dispatcher.dart';
import 'package:glp_runtime/vglp/constructs.dart' show listEnd;

const _programs = '../programs';

void main() {
  final dir = Directory('$_programs/vglp');
  if (!File('${dir.path}/${DispatcherSource.fileName}').existsSync()) {
    // The generic source is the compilation's input; without it there is
    // nothing to emit, and these tests would check nothing.
    return;
  }
  // The scope of a module directly under the root, programs/self.glp its one
  // layer, passed in.
  final scope = rootScope(File('$_programs/self.glp').absolute.path);
  final dispatcher = DispatcherSource.fromDirectory(dir.path);

  CanonicalProgram compile(String text) =>
      compileCanonical(text, dispatcher: dispatcher, scope: scope);

  Matcher refused(String why) => throwsA(isA<CompileError>()
      .having((e) => e.message, 'message', contains(why)));

  // The line and column, from 1, at which [needle] first occurs in [text].
  (int, int) at(String text, String needle) {
    final i = text.indexOf(needle);
    final before = text.substring(0, i).split('\n');
    return (before.length, before.last.length + 1);
  }

  // A refusal with [why] in its message, at [line] and [column].
  Matcher refusedAt(String why, int line, int column) => throwsA(
      isA<CompileError>()
          .having((e) => e.message, 'message', contains(why))
          .having((e) => e.line, 'line', line)
          .having((e) => e.column, 'column', column));

  const card = '''
Peer ::= Constant.
Offer ::= offer(Peer).
Response ::= accept(Peer) ; refuse(Peer).
YesNo ::= yes ; no.
Card ::= card(Peer, YesNo?).
exported procedure (Card)*respond_coldcall(Offer?, Response).
(card(From?, Answer))*respond_coldcall(offer(From), Resp?) :-
    ground(From?) | decide(Answer?, From?, Resp).
procedure decide(YesNo?, Peer?, Response).
decide(yes, From, accept(From?)).
decide(no, From, refuse(From?)).
''';

  group('the dispatcher', () {
    test('its generic source is a module that loads and type-checks by '
        'itself, parameterised in the program\'s questions and naming no '
        'construct process (B)', () {
      final engine = GlpEngine(
          rootSelfGlpPath: File('$_programs/self.glp').absolute.path);
      expect(
          engine.loadFile(
              File('${dir.path}/${DispatcherSource.fileName}').absolute.path),
          isTrue);
      // No clause calls a construct process, and no type is left for the
      // compilation to supply but the questions, the parameter Q.
      final calls = {
        for (final p in dispatcher.module.procedures)
          for (final c in p.clauses)
            for (final g in c.body ?? const []) g.functor
      };
      expect(calls, isNot(contains('construct')));
      expect(dispatcher.module.typeDefs.map((t) => t.name),
          containsAll(['Ask', 'Spawn', 'Inputs', 'Route', 'Routes', 'Deads']));
      // The person channel, a grant, its path and a draw are the root's
      // (programs/self.glp; vGLP, Section 6.3).
      expect(dispatcher.module.typeDefs.map((t) => t.name),
          isNot(anyOf(contains('Input'), contains('Path'), contains('Draw'),
              contains('PersonIn'), contains('PersonOut'))));
      expect(dispatcher.module.typeDefs.map((t) => t.name),
          isNot(contains('Handle')));
    });

    test('is emitted from programs/vglp/dispatcher.glp: the program\'s '
        'dispatch/3 exported, reading the ask stream and the person channel '
        'and giving the program its end of one, and spawning the generic '
        'dispatch/4 and constructs/1', () {
      final c = compile(card);
      expect(c.dispatchName, 'dispatch');
      expect(
          c.source,
          contains('exported procedure dispatch(Stream(Ask(Question))?, '
              'PersonChannel(Drawn)?, Channel(Stream(Input(Drawn)), Stream(Draw(Drawn)))).'));
      expect(
          c.source,
          contains('dispatch(Asks, PCh, MCh?) :- dispatch(Asks?, PCh?, MCh, '
              'Ss), constructs(Ss?).'));
      // The generic dispatch/4, parameterised in the questions and in the
      // person channel's type, unexported.
      expect(
          c.source,
          contains('\nprocedure(Q, T) dispatch(Stream(Ask(Q))?, '
              'PersonChannel(T)?, Channel(Stream(Input(T)), Stream(Draw(T))), '
              'Stream(Spawn(Q, T))).'));
      expect(c.source, isNot(contains('Draw ::= ')));
      expect(c.source, contains('Ask(Q) ::= ask(Constant, Q).'));
      expect(
          c.source,
          contains('Spawn(Q, T) ::= spawn(Integer, Q, Inputs(T), '
              'Stream(Draw(T))?).'));
      // The person channel's type, the values the program draws under the
      // functors of its asks and the grants' raw inputs (vGLP, Definition
      // "Construct Process").
      expect(c.source, contains('Drawn ::= card_w(View_card) ; YesNo.'));
      // On an ask it writes the spawn of the construct process with the next
      // identifier, keeping the writer of its grants and the reader of its
      // draws; constructs/1 calls construct/4 on each spawn.
      expect(
          c.source,
          contains('serve([ask(_, Q) | Es], CInto?, DOut?, Rs, Xs, N, '
              '[spawn(N?, Q?, Gs?, Ds) | Ss?]) :- ground(N?) | '
              'merge(Ds?, CInto1?, CInto)'));
      // The asks, the grants and the draws taken in turn, merged into one
      // stream by fair/5 (vGLP 2026-10-14 23:05 UTC).
      expect(c.source,
          contains('fair(ask, Asks?, Inputs?, COut?, Es), serve(Es?, COut, '));
      expect(
          c.source,
          contains('constructs([spawn(Id, Q, Gs, Ds?) | Ss]) :- '
              'construct(Id?, Q?, Gs?, Ds), constructs(Ss?).'));
      expect(c.source, contains('constructs([]).'));
      // A grant is input(Id, P, R), routed whole by Id, and the question at
      // P reads the input from it (C).
      expect(c.source, isNot(contains('Input ::= ')));
      expect(c.source, isNot(contains('Path ::= ')));
      expect(
          c.source,
          contains('split_grants([input(Id, P, R) | Gs], '
              '[input(Id?, P?, R?) | Is?], Ms?) :- split_grants(Gs?, Is, '
              'Ms).'));
      expect(
          c.source,
          contains('route_grant(input(Id, P, R), [route(Id1, '
              '[input(Id?, P?, R?) | Gs1?]) | Rs], [route(Id1?, Gs1) | '
              'Rs?]) :- (Id? =?= Id1?) | true.'));
      expect(
          c.source,
          contains('answer_yesNo(P, X?, [input(Id, P1, R) | Gs], Gs1?, '
              'Done?) :- P1? =?= P?, ground(R?) | form_yesNo(R?, F), '
              'take_yesNo(F?, P?, X, input(Id?, P1?, R?), Gs?, Gs1, Done).'));
    });

    test('its person channel and a construct\'s grants never close: they are '
        'typed without [], no clause reads a [] of them, and a withdrawn '
        'construct\'s grant writer goes to Deads (Q1)', () {
      final c = compile(card);
      expect(c.source, contains('Inputs(T) ::= [Input(T) | Inputs(T)].'));
      expect(c.source, contains('Route(T) ::= route(Integer, Inputs(T)?).'));
      expect(c.source,
          contains('Deads(T) ::= [] ; [Inputs(T)? | Deads(T)].'));
      expect(
          c.source,
          contains('procedure(T) split_grants(PersonIn(T)?, Inputs(T), '
              'Stream(Input(T))).'));
      expect(
          c.source,
          contains('procedure(Q, T) serve(Events(Q, T)?, Stream(Draw(T)), '
              'PersonOut(T), Routes(T)?, Deads(T)?, Integer?, '
              'Stream(Spawn(Q, T))).'));
      // No clause for a closed person channel or closed grants, and nothing
      // that closes a construct's grants.
      expect(c.source, isNot(contains('split_grants([], ')));
      expect(c.source, isNot(contains('serve([], [], ')));
      expect(c.source, isNot(contains('drain(')));
      expect(c.source, isNot(contains('close_routes(')));
      expect(c.source, isNot(contains('answer_yesNo(_?, [], ')));
      expect(
          c.source,
          contains('remove_route(Id, [route(Id1, Gs?) | Rs], Rs?, Xs, '
              '[Gs | Xs?]) :- (Id? =?= Id1?) | true.'));
    });

    test('no clause it emits has an anonymous reader (GLP-Spec\'s Remark '
        '"Anonymous Variables", c3d3fc6)', () {
      final c = compile(card);
      final clauses = c.source.split('\n').where((l) =>
          l.isNotEmpty &&
          !l.startsWith('%') &&
          !l.startsWith('procedure') &&
          !l.startsWith('exported') &&
          !l.contains('::='));
      for (final l in clauses) {
        expect(l, isNot(contains('_?')), reason: l);
      }
    });

    test('its names, and the construct processes\', are fresh against the '
        'program\'s', () {
      final c = compile('''
T ::= t.
Draw ::= d.
Ask ::= a.
procedure (T?)*dispatch(Draw?).
(t)*dispatch(_).
procedure construct(Draw?).
construct(_).
procedure constructs(Draw?).
constructs(_).
procedure run(Draw?).
run(_).
''');
      expect(c.dispatchName, 'dispatch_1');
      expect(c.constructName, 'construct_1');
      expect(c.askType, 'Ask_1');
      expect(c.source, contains('exported procedure dispatch_1('));
      expect(c.source, contains('procedure(Q, T) dispatch_1('));
      expect(c.source, contains('Ask_1(Q) ::= ask(Constant, Q).'));
      // The widget at the root's Widget(T), the type of the widget in a draw,
      // T the person channel's union (vGLP 668df7d, Section 6.3, the
      // paragraph after the construct process).
      // The views of a construct whose root the person writes are of its view
      // type, T ; input(Path) (vGLP, Section 6.3, "The construct process").
      expect(c.source, contains('View_t_r ::= T ; input(Path).'));
      // Its first view drawn, and then its grants handed to its questions,
      // a question being answered only once drawn (vGLP, Section 6.3, "The
      // construct process": "On a grant input(Id, Pos, R) for a question W
      // it holds and has drawn").
      expect(c.source, contains('procedure run_t_r(Integer?, Widget(Drawn)?, '
          'Stream(View_t_r)?, Done?, Inputs(Drawn)?, Inputs(Drawn), '
          'Stream(Draw(Drawn))).'));
      // On refresh the construct draws again what it last drew, the view V
      // it holds (vGLP d433f71, Section 6.3, "The construct process").
      expect(c.source, contains('procedure run_t_r_more(Integer?, Widget(Drawn)?, '
          'View_t_r?, Stream(View_t_r)?, Done?, Inputs(Drawn)?, Inputs(Drawn), '
          'Stream(Draw(Drawn))).'));
      expect(c.source, contains('constructs_1([spawn(Id, Q, Gs, Ds?) | Ss]) '
          ':- construct_1(Id?, Q?, Gs?, Ds), constructs_1(Ss?).'));
      expect(c.source, contains('construct_1(Id, t_r(X?), Gs, Ds?) :- '));
      // The program's own are untouched.
      expect(c.source, contains('procedure construct(Draw?).'));
      expect(c.source, contains('procedure constructs(Draw?).'));
      expect(c.source, contains('procedure run(Draw?).'));
      expect(c.source, contains('Ask ::= a.'));
    });

    test('construct/4 is declared over the program\'s questions and its '
        'grants', () {
      final c = compile('''
T ::= t.
procedure (T?)*p.
(t)*p.
''');
      expect(c.source, contains('procedure construct(Integer?, Question?, '
          'Inputs(Drawn)?, Stream(Draw(Drawn))).'));
      expect(c.source,
          contains('procedure constructs(Stream(Spawn(Question, Drawn))?).'));
    });

    test('is not emitted without the generic source, and the compilation '
        'defines the asks itself', () {
      final c = compileCanonical(card, scope: scope);
      expect(c.dispatchName, isNull);
      expect(c.source, isNot(contains('procedure dispatch(')));
      expect(c.source, isNot(contains('construct(')));
      expect(c.source, isNot(contains('constructs(')));
      expect(c.source, contains('Ask(Q) ::= ask(Constant, Q).'));
    });
  });

  group('the construct process of a writer-mode question, Section 3\'s card',
      () {
    late String s;
    setUp(() => s = compile(card).source);

    test('shows the card the program writes, the person\'s position as input, '
        'and draws it with the default widget, a form', () {
      expect(
          s,
          contains('construct(Id, card_w(X), Gs, Ds?) :- '
              'present_card([], X?, Gs1?, _, Vs, Done), '
              'run_card_w(Id?, form(card, [field(\'Peer\', shown), field(\'YesNo\', '
              'buttons([yes, no]))]), Vs?, Done?, Gs?, Gs1, Ds).'));
      // The card drawn once written whole, its Peer written: "A construct
      // process has the bridge draw the widget of T once every reader in the
      // output it holds is assigned, with that output and its questions"
      // (vGLP, Section 6.3, "The construct process"); its question marked
      // with its position, the card's at the root [] and the question its
      // argument 2, [2] (C).  One view: the card is drawn once.
      expect(
          s,
          contains('present_card(P, card(H1, H2?), Gs, Gs1?, '
              '[card(H1?, input(M2?))], D2?) :- ground(P?), ground(H1?) | '
              'path(P?, 2, M2), path(P?, 2, Q2), '
              'answer_yesNo(Q2?, H2, Gs?, Gs1, D2).'));
      // No position is drawn pending, and nothing waits on a card not yet
      // written but present_card itself, which suspends on it.
      expect(s, isNot(contains('pending')));
      expect(s, isNot(contains('present_card_wait')));
      expect(s, isNot(contains('Pending(')));
      expect(s, contains('procedure path(Path?, Integer?, Path).'));
      // Its views of the view type: the Peer as written, the question
      // Questioned(YesNo) (vGLP, Section 6.3, "The construct process").
      expect(s, contains('View_card ::= card(Peer, Questioned(YesNo)).'));
      expect(s, contains('Questioned(S) ::= S ; input(Path).'));
      // The first view drawn before the grants reach the question.
      expect(
          s,
          contains('run_card_w(Id, W, [V | Vs], Done, Gs, Gs1?, '
              '[draw(Id?, W?, card_w(V?)) | Ds?]) :- '
              'ground(Id?), ground(W?), ground(V?) | '
              'run_card_w_more(Id?, W?, V?, Vs?, Done?, Gs?, Gs1, Ds).'));
      // A refresh draws the last view again and reaches no question; a grant
      // input(Id, P, R) goes on to the questions (vGLP d433f71, Section 6.3).
      expect(
          s,
          contains('run_card_w_more(Id, W, V, Vs, Done, [refresh | Gs], Gs1?, '
              '[draw(Id?, W?, card_w(V?)) | Ds?]) :- '
              'ground(Id?), ground(W?), ground(V?) | '
              'run_card_w_more(Id?, W?, V?, Vs?, Done?, Gs?, Gs1, Ds).'));
      expect(
          s,
          contains('run_card_w_more(Id, W, V, Vs, Done, [input(I, P, R) | Gs], '
              '[input(I?, P?, R?) | Gs1?], Ds?) :- '
              'run_card_w_more(Id?, W?, V?, Vs?, Done?, Gs?, Gs1, Ds).'));
      expect(
          s,
          contains('run_card_w_last(Id, W, V, Done, [refresh | Gs], Gs1?, '
              '[draw(Id?, W?, card_w(V?)) | Ds?]) :- '
              'ground(Id?), ground(W?), ground(V?) | '
              'run_card_w_last(Id?, W?, V?, Done?, Gs?, Gs1, Ds).'));
    });

    test('binds the question with the term the person\'s input forms, by '
        'clauses typed at its type, the result carrying the term, a grant of '
        'no such term passed on', () {
      // The person's raw input is of the person channel's type, T, Drawn,
      // YesNo being the type of a question (vGLP, Section 6.3, "The construct
      // process": "the grants' raw inputs are of the types of its questions").
      expect(s, contains('procedure form_yesNo(Drawn?, Formed(YesNo)).'));
      expect(s, contains('form_yesNo(yes, formed(yes)).'));
      expect(s, contains('form_yesNo(no, formed(no)).'));
      expect(s, contains('form_yesNo(_, refused) :- otherwise | true.'));
      expect(
          s,
          contains('procedure take_yesNo(Formed(YesNo)?, Path?, YesNo, '
              'Input(Drawn)?, Inputs(Drawn)?, Inputs(Drawn), Done).'));
      expect(s, contains('take_yesNo(formed(V), _, V?, _, Gs, Gs?, done).'));
      expect(
          s,
          contains('take_yesNo(refused, P, X?, G, Gs, [G? | Gs1?], Done?) :- '
              'answer_yesNo(P?, X, Gs?, Gs1, Done).'));
      expect(
          s,
          contains('procedure answer_yesNo(Path?, YesNo, Inputs(Drawn)?, '
              'Inputs(Drawn), Done).'));
      // A question whose reader the program has dropped is closed, its
      // grants passed on (vGLP 0f8d032, the paragraph "The compilation is
      // defined").
      expect(
          s,
          contains('answer_yesNo(_, W?, Gs, Gs?, done) :- '
              'widowed_writer(W) | true.'));
      // A grant for another position goes on through take_N's refused
      // clause, whole (C); a refresh is passed on.
      expect(
          s,
          contains(r'answer_yesNo(P, X?, [input(Id, P1, R) | Gs], Gs1?, '
              r'Done?) :- P1? =?\= P? | take_yesNo(refused, P?, X, '
              'input(Id?, P1?, R?), Gs?, Gs1, Done).'));
      expect(
          s,
          contains('answer_yesNo(P, X?, [refresh | Gs], [refresh | Gs1?], '
              'Done?) :- answer_yesNo(P?, X, Gs?, Gs1, Done).'));
    });
  });

  group('the construct process of a reader-mode question', () {
    test('a menu of forms: the whole term the person\'s, formed from the '
        'grant alternative by alternative, a primitive by its guard', () {
      final s = compile('''
Request ::= post(String) ; quit.
procedure (Request?)*agent(Integer?).
(post(T))*agent(_) :- ground(T?) | true.
(quit)*agent(_).
''').source;
      expect(
          s,
          contains('construct(Id, request_r(X?), Gs, Ds?) :- '
              'answer_request([], X, Gs1?, _, Done), run_request_r(Id?, menu([form(post, '
              "[field('String', text)]), button(quit)]), [input([])], Done?, "
              'Gs?, Gs1, Ds).'));
      expect(s,
          contains('form_request(post(R1), F?) :- form_string(R1?, F1), '
              'join_request_post_1(F1?, F).'));
      expect(s,
          contains('join_request_post_1(formed(X1), formed(post(X1?))).'));
      expect(s, contains('join_request_post_1(refused, refused).'));
      expect(s, contains('form_request(quit, formed(quit)).'));
      // The term is written in the body, where the guard narrows the input
      // (Q2).
      expect(s, contains('form_string(R, F?) :- string(R?) | '
          'F = formed(R?).'));
    });

    test('form_any, which no construct calls, the type _ refused everywhere '
        'in an interactive type, is not emitted; the formers of the '
        'primitives are (vGLP #8 Cowork, 2026-10-11 17:24 UTC, NOTED)', () {
      final s = compile('''
Request ::= post(String) ; quit.
procedure (Request?)*agent(Integer?).
(post(T))*agent(_) :- ground(T?) | true.
(quit)*agent(_).
''').source;
      // The formers of the primitives a construct calls, each typed over
      // the type of the input it forms, and only those: one no call
      // instantiates has no well-typing (TGLP, parameterized-types.tex,
      // sec:abstract-parameters).
      expect(s, contains('procedure(T) form_string(T?, Formed(String)).'));
      for (final f in ['integer', 'number', 'real', 'constant', 'module']) {
        expect(s, isNot(contains('procedure(T) form_$f(')));
      }
      expect(s, isNot(contains('form_any')));
    });

    test('a union with a primitive alternative: the primitive formed by its '
        'guard, the term written in the body (Q2)', () {
      final s = compile('''
Amount ::= Integer ; none.
Bid ::= bid(Amount, String).
procedure (Bid?)*offer(Bid).
(B)*offer(B?).
''').source;
      // Amount is a position of the question's type, not a question's type,
      // so its former takes an Amount.
      expect(s, contains('procedure form_amount(Amount?, Formed(Amount)).'));
      expect(s, contains('form_amount(none, formed(none)).'));
      expect(s,
          contains('form_amount(R, F?) :- integer(R?) | F = formed(R?).'));
      expect(s, contains('form_amount(_, refused) :- otherwise | true.'));
    });

    test('a stream: an input box that stays open, one element per '
        'submission', () {
      final s = compile('''
Peer ::= Constant.
Msg ::= msg(Peer, String).
procedure (Stream(String)?)*chat(Peer?, Stream(Msg)).
(Ms)*chat(Peer, Out?) :- ground(Peer?) | send_all(Peer?, Ms?, Out).
procedure send_all(Peer?, Stream(String)?, Stream(Msg)).
send_all(Peer, [M|Ms], [msg(Peer?, M?)|Out?]) :-
    ground(Peer?) | send_all(Peer?, Ms?, Out).
send_all(_, [], []).
''').source;
      // The stream's own position, the root [], is that of every element
      // the person submits (C).
      expect(
          s,
          contains('construct(Id, stream_string_r(X?), Gs, Ds?) :- '
              'answer_stream_string([], X, Gs1?, _, Done), '
              'run_stream_string_r(Id?, input_box(text), [input([])], Done?, '
              'Gs?, Gs1, Ds).'));
      expect(
          s,
          contains('take_stream_string(formed(V), P, [V? | X1?], _, Gs, Gs1?, '
              'Done?) :- answer_stream_string(P?, X1, Gs?, Gs1, Done).'));
    });

    test('a structure with a date and a peer, and a nested structure', () {
      final s = compile('''
Peer ::= Constant.
Date ::= Integer.
Lot ::= lot(Integer, Date).
Order ::= order(Peer, Lot) ; cancel.
procedure (Order?)*order(Order).
(O)*order(O?).
''').source;
      // Date ::= Integer is drawn by its definition, a number field: the
      // paper names no date field (vGLP #18 Cowork, Code_inbox 2026-10-20
      // 21:00 UTC: "drop the Date case").
      expect(
          s,
          contains("menu([form(order, [field('Peer', peer), field('Lot', "
              "form(lot, [field('Integer', number), field('Date', number)]))]), "
              'button(cancel)])'));
      expect(
          s,
          contains('form_order(order(R1, R2), F?) :- '
              'form_constant(R1?, F1), form_lot(R2?, F2), '
              'join_order_order_2(F1?, F2?, F).'));
      // Formed where both children formed, refused where either is, one
      // clause per position (item 3).
      expect(
          s,
          contains('join_order_order_2(formed(X1), formed(X2), '
              'formed(order(X1?, X2?))).'));
      expect(s, contains('join_order_order_2(refused, _, refused).'));
      expect(s, contains('join_order_order_2(_, refused, refused).'));
      expect(s, isNot(contains('all_formed')));
    });
  });

  group('a position the person writes of type Real (item 6)', () {
    test('is built: formed by real/1, its default widget the number field '
        '(Definition "Widget Declaration, Default Widget" at c2e8b57)', () {
      final c = compile('''
Price ::= price(Real).
procedure (Price?)*quote(Price).
(P)*quote(P?).
''');
      expect(c.widgets['Price?'], "form(price, [field('Real', number)])");
      expect(
          c.source,
          contains('form_price(price(R1), F?) :- form_real(R1?, F1), '
              'join_price_price_1(F1?, F).'));
      expect(c.source, contains('procedure(T) form_real(T?, Formed(Real)).'));
      expect(c.source,
          contains('form_real(R, F?) :- real(R?) | F = formed(R?).'));
    });

    test('a primitive alternative Real of a union is formed by real/1, and '
        'the Real the program writes is shown on real/1', () {
      final s = compile('''
Amount ::= Real ; none.
procedure (Amount?)*bid(Amount).
(A)*bid(A?).
''').source;
      expect(s, contains('form_amount(R, F?) :- real(R?) | F = formed(R?).'));
      expect(s, isNot(contains('form_amount(R, F?) :- number(')));
      final w = compile('''
YesNo ::= yes ; no.
Val ::= Real ; ask(YesNo?).
procedure (Val)*show(YesNo).
(ask(A))*show(A?).
''').source;
      expect(w,
          contains('present_val(_, X, Gs, Gs?, [X?], done) :- real(X?) | '
              'true.'));
    });
  });

  group('views that change', () {
    test('a stream the program writes beside one the person writes: a thread '
        'drawn once written whole, closed, and an input box', () {
      final s = compile('''
Board ::= board(List(Integer), Stream(String)?).
procedure (Board)*game(Stream(String)).
(board([1, 2, 3], Moves))*game(Moves?).
''').source;
      expect(
          s,
          contains("form(board, [field('List(Integer)', thread), "
              "field('Stream(String)', input_box(text))])"));
      // The thread drawn once written whole, closed: "once every reader in
      // the output it holds is assigned" (vGLP, Section 6.3, "The construct
      // process"), an unwritten tail being such a reader; the board drawn
      // once, the person's stream an open question of its own.
      expect(
          s,
          contains('present_board(P, board(H1, H2?), Gs, Gs1?, '
              '[board(H1?, input(M2?))], D2?) :- ground(P?), ground(H1?) | '
              'path(P?, 2, M2), path(P?, 2, Q2), '
              'answer_stream_string(Q2?, H2, Gs?, Gs1, D2).'));
      expect(s, contains('View_board ::= board(List(Integer), '
          'Questioned(Stream(String))).'));
      expect(s, isNot(contains('thread(P')));
      expect(s, isNot(contains('comb_board')));
    });

    // Its Peers was `[] ; [Peer | Peers]` until vGLP #8 Cowork's ruling of
    // 2026-10-11 15:47 UTC (item 1), which refuses it wherever it stands, a
    // list cell outside a Stream or a List; it is a Stream here.
    test('a list the program writes, with a choice of its element coming '
        'back: a picker', () {
      final s = compile('''
Peer ::= Constant.
Peers ::= List(Peer).
Pick ::= pick(Peers, Peer?).
procedure (Pick)*choose(Peer).
(pick([bob, carol], P))*choose(P?).
''').source;
      expect(s, contains('run_pick_w(Id?, picker, Vs?, Done?, Gs?, Gs1, Ds)'));
      // The list drawn as written, once written whole.
      expect(
          s,
          contains('present_pick(P, pick(H1, H2?), Gs, Gs1?, '
              '[pick(H1?, input(M2?))], D2?) :- ground(P?), ground(H1?) | '));
    });

    test('a structure the program writes holding one with a question', () {
      final s = compile('''
Peer ::= Constant.
YesNo ::= yes ; no.
Inner ::= inner(Peer, YesNo?).
Outer ::= outer(Integer, Inner, String?).
procedure (Outer)*nested(YesNo, String).
(outer(7, inner(bob, A), S))*nested(A?, S?).
''').source;
      expect(
          s,
          contains("form(outer, [field('Integer', shown), field('Inner', "
              "form(inner, [field('Peer', shown), field('YesNo', "
              "buttons([yes, no]))])), field('String', text)])"));
      // The nested structure's position is its argument's, [2], and its
      // question's below it [2, 2]; the outer question's is [3] (C).  The
      // Integer the program writes is drawn as written, once written; the
      // outer structure's view formed once each argument has its first, so
      // the whole is drawn once written whole (vGLP, Section 6.3, "The
      // construct process").
      expect(
          s,
          contains('present_outer(P, outer(H1, H2, H3?), Gs, Gs2?, Vs?, '
              'Done?) :- ground(P?), ground(H1?) | path(P?, 2, Q2), '
              'present_inner(Q2?, H2?, Gs?, Gs1, V2, D2), path(P?, 3, M3), '
              'path(P?, 3, Q3), answer_string(Q3?, H3, Gs1?, Gs2, D3), '
              'all_done([D2?, D3?], Done), '
              'start_outer_outer_3([H1?], V2?, [input(M3?)], Vs).'));
      expect(
          s,
          contains('present_inner(P, inner(H1, H2?), Gs, Gs1?, '
              '[inner(H1?, input(M2?))], D2?) :- ground(P?), ground(H1?) | '
              'path(P?, 2, M2), path(P?, 2, Q2), '
              'answer_yesNo(Q2?, H2, Gs?, Gs1, D2).'));
      // No view of it changes once drawn: the first of each argument's
      // views makes the structure's one view.
      expect(
          s,
          contains('start_outer_outer_3([V1 | _], [V2 | _], [V3 | _], '
              '[outer(V1?, V2?, V3?)]).'));
      expect(s, contains('View_outer ::= outer(Integer, View_inner, '
          'Questioned(String)).'));
      expect(s, isNot(contains('present_inner_wait')));
      expect(s, isNot(contains('pending')));
    });

    test('a writer-mode type with no reader in it is an answer type, and its '
        'question has no construct (IVMAT, Section 7 and Appendix B)', () {
      final s = compile('''
Note ::= note(String).
procedure (Note)*tell(String?).
(note(T?))*tell(T).
''').source;
      expect(s, contains('Question ::= tell(String, Note?).'));
      expect(s, isNot(contains('construct')));
    });
  });

  group('the grant names its question: input(Id, P, R) (C)', () {
    test('a construct holding two questions of one type marks each with its '
        'own position, and one answer_N serves both, each called with its '
        'own', () {
      final s = compile('''
Peer ::= Constant.
YesNo ::= yes ; no.
Both ::= both(Peer, YesNo, YesNo).
Card ::= card(Peer, YesNo?, YesNo?).
procedure (Card)*respond(Peer?, Both).
(card(From?, A, B))*respond(From, Both?) :-
    ground(From?) | both(From?, A?, B?, Both).
procedure both(Peer?, YesNo?, YesNo?, Both).
both(P, A, B, both(P?, A?, B?)).
''').source;
      expect(
          s,
          contains('present_card(P, card(H1, H2?, H3?), Gs, Gs2?, '
              '[card(H1?, input(M2?), input(M3?))], Done?) :- ground(P?), '
              'ground(H1?) | path(P?, 2, M2), path(P?, 2, Q2), '
              'answer_yesNo(Q2?, H2, Gs?, Gs1, D2), path(P?, 3, M3), '
              'path(P?, 3, Q3), answer_yesNo(Q3?, H3, Gs1?, Gs2, D3), '
              'all_done([D2?, D3?], Done).'));
      expect('procedure answer_yesNo('.allMatches(s), hasLength(1));
      expect(
          s,
          contains('answer_yesNo(P, X?, [input(Id, P1, R) | Gs], Gs1?, '
              'Done?) :- P1? =?= P?, ground(R?) | form_yesNo(R?, F), '
              'take_yesNo(F?, P?, X, input(Id?, P1?, R?), Gs?, Gs1, Done).'));
    });

    // Until vGLP #7 Cowork's ruling of 2026-10-11 14:31 UTC (item 2) a list
    // cell the program writes held questions here, at [1] and [2, 1]; a list
    // cell is now a Stream's or a List's, and one outside them holding a
    // question is refused (vGLP, Definition "Volitional Procedure,
    // Interactive Type": a list cell outside them is none of the types an
    // interactive type is built from).
    test('the position is the path of argument indices from the root, and a '
        'list cell the program writes holding a question, outside a Stream '
        'or a List, is refused', () {
      const src = '''
YesNo ::= yes ; no.
Nil ::= [].
Tail ::= [YesNo? | Nil].
Two ::= [YesNo? | Tail].
procedure (Two)*pair(YesNo, YesNo).
([A, B])*pair(A?, B?).
''';
      final (l, c) = at(src, 'procedure (Two)');
      expect(
          () => compile(src),
          refusedAt(
              'The interactive type Two is refused: the program writes Two, '
              'a list cell of which is neither a Stream nor a List, holding a '
              'question, and an interactive type is "built from '
              'constants, String, Integer, Real, Key, Constant, Module, named '
              'types so built, tuples and unions, and Stream or List" (vGLP, '
              'Definition "Volitional Procedure, Interactive Type")',
              l,
              c));
    });

    // An alternative holding no question is drawn as written, once written
    // whole, its view waiting for it, ground(H1?), and does not read its
    // position (vGLP, Section 6.3, "The construct process": the output drawn
    // "once every reader in the output it holds is assigned").  From vGLP
    // 118e04d to vGLP #24 6(i) it was drawn pending at its position until
    // written whole.
    test('an alternative holding no question is drawn as written, once '
        'written whole, and one reading its position once does not guard on '
        'it', () {
      final s = compile('''
Peer ::= Constant.
YesNo ::= yes ; no.
Inner ::= inner(Peer, YesNo?).
T ::= a(Integer) ; b(Inner).
procedure (T)*mixed(YesNo).
(b(inner(bob, A)))*mixed(A?).
''').source;
      expect(s,
          contains('present_t(_, a(H1), Gs, Gs?, [a(H1?)], done) :- '
              'ground(H1?) | true.'));
      expect(
          s,
          contains('present_t(P, b(H1), Gs, Gs1?, Vs?, D1?) :- '
              'path(P?, 1, Q1), present_inner(Q1?, H1?, Gs?, Gs1, V1, D1), '));
    });
  });

  group('the functor of a moded interactive type in Question', () {
    test('the same type in both modes is two', () {
      final c = compile('''
YesNo ::= yes ; no.
Card ::= card(YesNo?).
procedure (Card?)*ask(Integer?).
(card(yes))*ask(_).
procedure (Card)*tell(Integer?).
(card(_))*tell(_).
''');
      expect(c.functors, {'Card?': 'card_r', 'Card': 'card_w'});
      expect(c.source, contains('Question ::= card_r(Card?) ; card_w(Card).'));
    });

    test('two moded types that give one functor are told apart in the order '
        'of their declarations', () {
      final c = compile('''
A_b ::= x.
A(T) ::= a(T).
B ::= y.
procedure (A_b?)*f(Integer?).
(x)*f(_).
procedure (A(B)?)*g(Integer?).
(a(y))*g(_).
''');
      expect(c.functors, {'A_b?': 'a_b_r', 'A(B)?': 'a_b_r_2'});
      expect(c.source, contains('Question ::= a_b_r(A_b?) ; a_b_r_2(A(B)?).'));
    });
  });

  // "The union is formed over the alternatives of these types, an
  // alternative common to two of them taken once, and the compilation
  // refuses a program two of whose alternatives have one functor and arity
  // and differ, since the alternatives of a union have distinct functors"
  // (vGLP, sections/parts/dispatcher.tex, after the dispatcher; vGLP,
  // 2026-10-16 12:05 UTC, Udi: yes).
  group('the union of the person channel\'s type over the alternatives of '
      'the raw inputs\' types', () {
    test('YesNo and Pick in one program give yes ; no ; yes(MyChild), the '
        'common no taken once, and the program loads', () {
      final c = compile('''
YesNo ::= yes ; no.
MyChild ::= Constant.
Pick ::= yes(MyChild) ; no.
procedure (YesNo?)*ok(Stream(YesNo)).
(A)*ok([A?]).
procedure (Pick?)*pick(Stream(Pick)).
(P)*pick([P?]).
''');
      expect(c.source,
          contains('Drawn ::= yesNo_r(View_yesNo_r) ; pick_r(View_pick_r) ; YesNo ; yes(MyChild).'));
      final f = File('$_programs/vglp_union_fixture_${pid}_'
          '${DateTime.now().microsecondsSinceEpoch}.glp');
      try {
        f.writeAsStringSync(c.source);
        final engine = GlpEngine(
            rootSelfGlpPath: File('$_programs/self.glp').absolute.path);
        expect(engine.loadFile(f.absolute.path), isTrue);
      } finally {
        if (f.existsSync()) f.deleteSync();
      }
    });

    test('two alternatives of one functor and arity that differ are refused, '
        'naming the two', () {
      expect(
          () => compile('''
MyChild ::= Constant.
Pick ::= yes(MyChild) ; no.
Count ::= yes(Integer) ; none.
procedure (Pick?)*pick(Stream(Pick)).
(P)*pick([P?]).
procedure (Count?)*count(Stream(Count)).
(N)*count([N?]).
'''),
          refused('have the alternatives yes(MyChild) and yes(Integer), of '
              'one functor and arity, which differ'));
    });
  });

  group('a functor that is not a name (vGLP #6 Cowork, 2026-10-11 12:55 UTC, '
      'Task A)', () {
    test('names its join and start procedures by its characters made a name, '
        'each one outside a name replaced by `_`', () {
      final s = compile('''
Choice ::= a ; b.
Pick ::= 'odd one'(Choice).
procedure (Pick?)*pick(Pick).
(P)*pick(P?).
''').source;
      expect(
          s,
          contains("form_pick('odd one'(R1), F?) :- form_choice(R1?, F1), "
              'join_pick_odd_one_1(F1?, F).'));
      expect(s,
          contains("join_pick_odd_one_1(formed(X1), formed('odd one'(X1?)))."));
      expect(s, isNot(contains('join_pick_odd one')));
      // A structure whose views are combined, one of its arguments holding a
      // question in a structure the program writes.
      final w = compile('''
YesNo ::= yes ; no.
Inner ::= inner(Integer, YesNo?).
Board ::= 'the board'(Inner, String?).
procedure (Board)*game(YesNo, String).
('the board'(inner(1, A), M))*game(A?, M?).
''').source;
      expect(w, contains('start_board_the_board_2('));
      expect(w, isNot(contains('start_board_the board')));
    });

    test('two functors made one name are told apart by `_2`, as the '
        'Definition\'s t is', () {
      final s = compile('''
Choice ::= a ; b.
Pick ::= 'odd one'(Choice) ; odd_one(Choice) ; 'odd-one'(Choice).
procedure (Pick?)*pick(Pick).
(P)*pick(P?).
''').source;
      expect(
          s,
          contains("form_pick('odd one'(R1), F?) :- form_choice(R1?, F1), "
              'join_pick_odd_one_1(F1?, F).'));
      expect(
          s,
          contains('form_pick(odd_one(R1), F?) :- form_choice(R1?, F1), '
              'join_pick_odd_one_1_2(F1?, F).'));
      expect(
          s,
          contains("form_pick('odd-one'(R1), F?) :- form_choice(R1?, F1), "
              'join_pick_odd_one_1_3(F1?, F).'));
      expect(s,
          contains('join_pick_odd_one_1_2(formed(X1), formed(odd_one(X1?))).'));
    });
  });

  // vGLP #6 Cowork, 2026-10-11 12:55 UTC, Task B, from Definition "Widget
  // Declaration, Default Widget" and the Answer rule of Definition "vmaGLP
  // Transition System" (vGLP 90988ea).  The runs are elicitation_test's.
  group('Task B (1): a list the person writes', () {
    test('draws the stream widget with a button that ends the list, [] its '
        'answer on the end button\'s grant, [end] (vGLP #7 Cowork, 2026-10-11 '
        '14:31 UTC, item 3); neither ref(T) nor form(\'.\', ...)', () {
      final c = compile('''
List(X) ::= [] ; [X | List(X)].
procedure (List(String)?)*names(List(String)).
(Ns)*names(Ns?).
''');
      expect(c.widgets['List(String)?'], 'input_list(text)');
      final s = c.source;
      expect(listEnd, '[end]');
      expect(
          s,
          contains('answer_list_string(P, [], [input(_, P1, [end]) | Gs], '
              'Gs?, done) :- P1? =?= P? | true.'));
      expect(s, isNot(contains('input(_, P1, [])')));
      expect(
          s,
          contains('take_list_string(formed(V), P, [V? | X1?], _, Gs, Gs1?, '
              'Done?) :- answer_list_string(P?, X1, Gs?, Gs1, Done).'));
      expect(s, isNot(contains('ref(')));
      expect(s, isNot(contains("form('.'")));
    });

    test('a List of no parameter is a list too', () {
      final c = compile('''
List ::= [] ; [Integer | List].
procedure (List?)*numbers(List).
(Ns)*numbers(Ns?).
''');
      expect(c.widgets['List?'], 'input_list(number)');
    });

    test('a stream is not ended by the person: no clause takes []', () {
      final c = compile('''
procedure (Stream(String)?)*lines(Stream(String)).
(Ls)*lines(Ls?).
''');
      expect(c.widgets['Stream(String)?'], 'input_box(text)');
      expect(c.source, isNot(contains('answer_stream_string(P, [], ')));
    });
  });

  // Until vGLP 092c9fe (vGLP #14 Cowork, 2026-10-18 11:50 UTC, Udi
  // approved) a recursive type other than a Stream or a List was refused,
  // "it has no other recursive type"; the Definition now admits one with no
  // mode inversion, and a type of [] and [E | S] not named Stream or List is
  // refused as the list cell outside them that it is.
  group('Task B (2): a recursive type the person writes that is neither a '
      'Stream nor a List', () {
    test('is admitted where it has no mode inversion (vGLP 092c9fe), formed '
        'by recursion on its definition, its widget finite by rec(T, W) and '
        'ref(T); a type of [] and [E | S] not named Stream or List is '
        'refused, a list cell outside them', () {
      const tree = '''
Tree ::= leaf ; node(Tree, Tree).
procedure (Tree?)*plant(Tree).
(T)*plant(T?).
''';
      final c = compile(tree);
      expect(
          c.widgets['Tree?'],
          "rec('Tree', menu([button(leaf), form(node, [field('Tree', "
          "ref('Tree')), field('Tree', ref('Tree'))])]))");
      expect(
          c.source,
          contains('form_tree(node(R1, R2), F?) :- form_tree(R1?, F1), '
              'form_tree(R2?, F2), join_tree_node_2(F1?, F2?, F).'));
      const names = '''
Names ::= [] ; [String | Names].
procedure (Names?)*name(Names).
(Ns)*name(Ns?).
''';
      final (l2, c2) = at(names, 'procedure');
      expect(
          () => compile(names),
          refusedAt(
              'The interactive type Names? is refused: the person writes '
              'Names, a list cell of which is neither a Stream nor a List, '
              'and an interactive type is "built from constants, String, '
              'Integer, Real, Key, Constant, Module, named types so built, '
              'tuples and unions, and Stream or List" (vGLP, Definition '
              '"Volitional Procedure, Interactive Type")',
              l2,
              c2));
    });

    test('a list cell the person writes outside a Stream or a List is refused '
        'too, and no form(\'.\', ...) is emitted', () {
      const pair = '''
Nil ::= [].
Pair ::= [Integer | Nil].
procedure (Pair?)*pair(Pair).
(P)*pair(P?).
''';
      final (l, c) = at(pair, 'procedure');
      expect(
          () => compile(pair),
          refusedAt(
              'The interactive type Pair? is refused: the person writes '
              'Pair, a list cell of which is neither a Stream nor a List, and '
              'an interactive type is "built from constants, String, '
              'Integer, Real, Key, Constant, Module, named types so built, '
              'tuples and unions, and Stream or List"',
              l,
              c));
    });
  });

  // vGLP 092c9fe, Definition "Volitional Procedure, Interactive Type": "An
  // interactive type is built from constants, String, Integer, Real, Key,
  // Constant, Module, named types so built, tuples and unions, and Stream or
  // List as the whole type or as an argument of a tuple, never under another
  // Stream or List, and a Stream only at a position the person writes; a
  // named type in it is recursive only if it has no mode inversion, and it
  // has no type parameter at a position the person writes."  vGLP #7 Cowork,
  // 2026-10-11 14:31 UTC, item 2: refused "a stream or list inside an
  // element of a stream or list the person writes; a list cell outside
  // Stream and List; ... wherever it holds a question, program-written
  // structures included"; a recursive type with a mode inversion since vGLP
  // 092c9fe, one with none admitted (vGLP #14 Cowork, 2026-10-18 11:50 UTC).
  group('the interactive types of the Definition (vGLP #7 Cowork, 2026-10-11 '
      '14:31 UTC, item 2; vGLP 092c9fe)', () {
    test('a stream or a list that is the element of a stream or a list the '
        'person writes is refused', () {
      const streams = '''
procedure (Stream(Stream(String))?)*lines(Stream(Stream(String))).
(Ls)*lines(Ls?).
''';
      expect(
          () => compile(streams),
          refusedAt(
              'The interactive type Stream(Stream(String))? is refused: the '
              'person writes Stream(Stream(String)), whose element '
              'Stream(String) is a stream or a list, and an interactive type '
              'has a Stream or a List "never under another Stream or List" '
              '(vGLP, Definition "Volitional Procedure, Interactive Type")',
              1,
              1));
      const lists = '''
List(X) ::= [] ; [X | List(X)].
procedure (List(List(Integer))?)*rows(List(List(Integer))).
(Rs)*rows(Rs?).
''';
      final (l, c) = at(lists, 'procedure');
      expect(
          () => compile(lists),
          refusedAt(
              'the person writes List(List(Integer)), whose element '
              'List(Integer) is a stream or a list',
              l,
              c));
    });

    test('a tuple \'.\'(H, T) is a list cell, refused outside a Stream or a '
        'List where it holds a question', () {
      const src = '''
Nil ::= [].
T ::= t('.'(Integer?, Nil)).
procedure (T)*cell(Integer).
(t([N]))*cell(N?).
''';
      final (l, c) = at(src, 'procedure');
      expect(
          () => compile(src),
          refusedAt(
              "the program writes '.'(Integer?, Nil), a list cell of which is "
              'neither a Stream nor a List, holding a question',
              l,
              c));
    });

    test('a Stream or a List that is an alternative of a union, neither the '
        'whole type nor an argument of a tuple, is refused', () {
      const src = '''
Maybe ::= none ; Stream(Integer).
procedure (Maybe?)*maybe(Maybe).
(M)*maybe(M?).
''';
      final (l, c) = at(src, 'procedure');
      expect(
          () => compile(src),
          refusedAt(
              'The interactive type Maybe? is refused: the person writes '
              'Maybe, a union one of whose alternatives is Stream(Integer), '
              'neither the whole type nor an argument of a tuple, and an '
              'interactive type has "Stream or List as the whole type or as '
              'an argument of a tuple"',
              l,
              c));
    });

    test('a recursive type with a mode inversion, holding a question, is '
        'refused in a structure the program writes too, the message naming '
        'the type and the inversion (vGLP 092c9fe)', () {
      const src = '''
YesNo ::= yes ; no.
Tree ::= leaf ; node(Tree, YesNo?).
Card ::= card(Integer, Tree).
procedure (Card)*grow(YesNo).
(card(1, node(leaf, A)))*grow(A?).
''';
      final (l, c) = at(src, 'procedure');
      expect(
          () => compile(src),
          refusedAt(
              'The interactive type Card is refused: the program writes '
              'Tree, a recursive type with a mode inversion, YesNo? in '
              'node(Tree, YesNo?), and a named type in an interactive type '
              '"is recursive only if it has no mode inversion" (vGLP, '
              'Definition "Volitional Procedure, Interactive Type")',
              l,
              c));
      // Recursive through a Stream: the element holds the stream again, a
      // stream under a stream.
      const through = '''
Thread ::= post(String, Stream(Thread)).
procedure (Thread?)*reply(Thread).
(T)*reply(T?).
''';
      final (l2, c2) = at(through, 'procedure');
      expect(
          () => compile(through),
          refusedAt(
              'The interactive type Thread? is refused: the person writes '
              'Stream(Thread), whose element Thread holds a stream or a '
              'list, and an interactive type has a Stream or a List "never '
              'under another Stream or List"',
              l2,
              c2));
    });

    // Until vGLP #8 Cowork's ruling of 2026-10-11 15:47 UTC (item 1) a
    // structure the program writes holding no question was shown as it was
    // written, a list cell there not refused; the refusals now hold over the
    // whole interactive type.
    test('a structure the program writes holding no question is refused too '
        'where it is not an interactive type, each refusal at the interactive '
        'type\'s line and column (vGLP #8 Cowork, 2026-10-11 15:47 UTC, item '
        '1)', () {
      // A type of [] and [E | S] not named Stream or List, a list cell
      // outside them: sGLP's Peers of coins.vglp and graph.vglp until their
      // rewrite.
      const recursive = '''
YesNo ::= yes ; no.
Peers ::= [] ; [Constant | Peers].
Menu ::= menu(Peers, YesNo?).
procedure (Menu)*choose(YesNo).
(menu([a, b], A))*choose(A?).
''';
      final (l1, c1) = at(recursive, 'procedure');
      expect(
          () => compile(recursive),
          refusedAt(
              'The interactive type Menu is refused: the program writes '
              'Peers, a list cell of which is neither a Stream nor a List, '
              'and an interactive type is "built from constants, String, '
              'Integer, Real, Key, Constant, Module, named types so built, '
              'tuples and unions, and Stream or List" (vGLP, Definition '
              '"Volitional Procedure, Interactive Type")',
              l1,
              c1));
      // A list cell outside a Stream or a List.
      const cell = '''
YesNo ::= yes ; no.
Nil ::= [].
Pair ::= [Integer | Nil].
Menu ::= menu(Pair, YesNo?).
procedure (Menu)*choose(YesNo).
(menu([1], A))*choose(A?).
''';
      final (l2, c2) = at(cell, 'procedure');
      expect(
          () => compile(cell),
          refusedAt(
              'The interactive type Menu is refused: the program writes '
              'Pair, a list cell of which is neither a Stream nor a List, and '
              'an interactive type is "built from constants, String, '
              'Integer, Real, Key, Constant, Module, named types so built, '
              'tuples and unions, and Stream or List" (vGLP, Definition',
              l2,
              c2));
      // A stream under a stream.
      const nested = '''
YesNo ::= yes ; no.
Feed ::= feed(List(Stream(String)), YesNo?).
procedure (Feed)*see(YesNo).
(feed([["a"]], A))*see(A?).
''';
      final (l3, c3) = at(nested, 'procedure');
      expect(
          () => compile(nested),
          refusedAt(
              'The interactive type Feed is refused: the program writes '
              'List(Stream(String)), whose element Stream(String) is a '
              'stream or a list, and an interactive type has a Stream or a '
              'List "never under another Stream or List" (vGLP, Definition',
              l3,
              c3));
      // A Stream as an alternative of a union.
      const union = '''
YesNo ::= yes ; no.
Maybe ::= none ; Stream(Integer).
Card ::= card(Maybe, YesNo?).
procedure (Card)*see(YesNo).
(card(none, A))*see(A?).
''';
      final (l4, c4) = at(union, 'procedure');
      expect(
          () => compile(union),
          refusedAt(
              'The interactive type Card is refused: the program writes '
              'Maybe, a union one of whose alternatives is Stream(Integer), '
              'neither the whole type nor an argument of a tuple, and an '
              'interactive type has "Stream or List as the whole type or as '
              'an argument of a tuple" (vGLP, Definition',
              l4,
              c4));
      // A writer-mode type with no reader in it is an answer type (IVMAT,
      // Section 7), and a list cell may be in it.
      const none = '''
Nil ::= [].
Pair ::= [Integer | Nil].
Note ::= note(Pair).
procedure (Note)*tell(Integer?).
(note([N?]))*tell(N).
''';
      expect(compile(none).source,
          contains('Question ::= tell(Integer, Note?).'));
    });

    test('its flat form, a Stream or a List or a named type defined as one, '
        'is shown as a thread, and no ref(T) or form(\'.\', ...) is emitted '
        '(sGLP\'s Peers and Wallet written List(Peer) and List(Holding))',
        () {
      final c = compile('''
Peer ::= Constant.
List(X) ::= [] ; [X | List(X)].
Holding ::= holding(Peer, Integer).
Peers ::= List(Peer).
Wallet ::= List(Holding).
Request ::= pay(Peer, Integer) ; swap(Peer, Integer).
Menu ::= menu(Peers, Wallet, Request?).
procedure (Menu)*ask(Peers?, Wallet?, Request).
(menu(Fs?, W?, R))*ask(Fs, W, R?).
''');
      expect(
          c.widgets['Menu'],
          // Wallet's elements are tuples the program writes, each a form
          // labelled by its arguments' declared types (Definition "Widget
          // Declaration, Default Widget"; vGLP #8 Cowork, 2026-10-13 08:15
          // UTC).
          "form(menu, [field('Peers', thread), field('Wallet', "
          "thread(form(holding, [field('Peer', shown), field('Integer', "
          "shown)]))), "
          "field('Request', menu([form(pay, [field('Peer', peer), "
          "field('Integer', number)]), form(swap, [field('Peer', peer), "
          "field('Integer', number)])]))])");
      expect(c.source, isNot(contains('ref(')));
      expect(c.source, isNot(contains("form('.'")));
    });

    test('a Stream a scope\'s definition names by its instantiation, '
        'Stream<Integer>, is the Stream it is: not refused as a recursive '
        'type where the program writes it (bonds_agent.vglp\'s SwapOffer, '
        'of its directory\'s self.glp)', () {
      final tmp = Directory.systemTemp.createTempSync('vglp_scope_');
      addTearDown(() => tmp.deleteSync(recursive: true));
      final self = File('${tmp.path}/self.glp')
        ..writeAsStringSync('Offer ::= offer(Integer, List(Integer)).\n');
      final inScope = buildAncestorScope(
          chain: [self.path],
          rootSelfGlpPath: File('$_programs/self.glp').absolute.path);
      final c = compileCanonical('''
YesNo ::= yes ; no.
Card ::= card(Offer, YesNo?).
procedure (Card)*see(Offer?, YesNo).
(card(O?, A))*see(O, A?).
''', dispatcher: dispatcher, scope: inScope);
      // The offer the program writes, a tuple, a form labelled by its
      // arguments' declared types (vGLP #8 Cowork, 2026-10-13 08:15 UTC).
      expect(
          c.widgets['Card'],
          "form(card, [field('Offer', form(offer, [field('Integer', shown), "
          "field('List(Integer)', thread)])), "
          "field('YesNo', buttons([yes, no]))])");
    });

    test('the type _ at a position the person writes is refused, none of the '
        'Definition\'s building blocks (vGLP #8 Cowork, 2026-10-11 15:47 UTC, '
        'item 3)', () {
      const why = 'is refused: the person writes a position of type _, none '
          'of the types an interactive type is built from, and an '
          'interactive type is "built from constants, String, Integer, '
          'Real, Key, Constant, Module, named types so built, tuples and '
          'unions, and Stream or List" (vGLP, Definition "Volitional '
          'Procedure, Interactive Type")';
      // A field of a form the person writes.
      const field = '''
Note ::= note(String, _).
procedure (Note?)*note(Note).
(N)*note(N?).
''';
      final (l1, c1) = at(field, 'procedure');
      expect(() => compile(field),
          refusedAt('The interactive type Note? $why', l1, c1));
      // A question inside a structure the program writes.
      const inside = '''
Card ::= card(Integer, _?).
procedure (Card)*see(_).
(card(1, X))*see(X?).
''';
      final (l2, c2) = at(inside, 'procedure');
      expect(() => compile(inside),
          refusedAt('The interactive type Card $why', l2, c2));
      // The element of a stream the person writes.
      const stream = '''
procedure (Stream(_)?)*any(Stream(_)).
(Xs)*any(Xs?).
''';
      expect(() => compile(stream),
          refusedAt('The interactive type Stream(_)? $why', 1, 1));
    });

    test('the type _ at a position the program writes is refused too, the '
        'type _ refused everywhere in an interactive type (vGLP #8 Cowork, '
        '2026-10-11 17:24 UTC, Q2)', () {
      const why = 'is refused: the program writes a position of type _, '
          'none of the types an interactive type is built from, and an '
          'interactive type is "built from constants, String, Integer, '
          'Real, Key, Constant, Module, named types so built, tuples and '
          'unions, and Stream or List" (vGLP, Definition "Volitional '
          'Procedure, Interactive Type")';
      // Beside a question, in a structure the program writes.
      const beside = '''
YesNo ::= yes ; no.
Card ::= card(_, YesNo?).
procedure (Card)*see(YesNo).
(card(1, A))*see(A?).
''';
      final (l1, c1) = at(beside, 'procedure');
      expect(() => compile(beside),
          refusedAt('The interactive type Card $why', l1, c1));
      // In an answer type, a type with no reader in it (IVMAT, Section 7).
      const note = '''
Note ::= note(_).
procedure (Note)*tell(Integer?).
(note(N?))*tell(N).
''';
      final (l2, c2) = at(note, 'procedure');
      expect(() => compile(note),
          refusedAt('The type Note of the answers of a volitional procedure '
              'is no answer type: note(_) has the open type _', l2, c2));
      // The element of a list the program writes.
      const thread = '''
procedure (List(_))*tell(List(_)?).
(Xs?)*tell(Xs).
''';
      expect(() => compile(thread),
          refusedAt('The type List(_) of the answers of a volitional '
              'procedure is no answer type: List(_) has a parameter', 1, 1));
    });

    test('a type parameter in an interactive type is refused outright, at a '
        'position the person writes or the program does, the message citing '
        'the Definition (vGLP #7 Cowork, 2026-10-11 14:31 UTC, item 1; vGLP '
        '2f1dc92)', () {
      const box = '''
Box(X) ::= box(X).
procedure(X) (Box(X)?)*take(X).
(box(V))*take(V?).
''';
      final (l1, c1) = at(box, 'procedure');
      const why = 'The interactive type Box(X)? is refused: the person writes '
          'a position of type X, a type parameter, and an interactive type '
          '"has no type parameter" (vGLP, Definition "Volitional Procedure, '
          'Interactive Type")';
      expect(() => compile(box), refusedAt(why, l1, c1));
      // The whole type a parameter, and a stream's element one.
      const whole = '''
procedure(X) (X?)*take(X).
(V)*take(V?).
''';
      expect(
          () => compile(whole),
          refusedAt(
              'The interactive type X? is refused: the person writes a '
              'position of type X, a type parameter',
              1,
              1));
      const stream = '''
procedure(E) (Stream(E)?)*takes(Stream(E)).
(Vs)*takes(Vs?).
''';
      expect(
          () => compile(stream),
          refusedAt(
              'The interactive type Stream(E)? is refused: the person writes '
              'a position of type E, a type parameter',
              1,
              1));
      // At a position the program writes a parameter is refused too: an
      // interactive type "has no type parameter" (vGLP 2f1dc92, Definition
      // "Volitional Procedure, Interactive Type"; vGLP #24, Code_inbox.md,
      // 2026-11-07 17:25 UTC); the card is written with a closed type.
      const open = '''
YesNo ::= yes ; no.
Card(X) ::= card(X, YesNo?).
procedure(X) (Card(X))*see(X?, YesNo).
(card(V?, A))*see(V, A?).
''';
      final (l3, c3) = at(open, 'procedure');
      expect(
          () => compile(open),
          refusedAt(
              'The interactive type Card(X) is refused: the program writes a '
              'position of type X, a type parameter, and an interactive type '
              '"has no type parameter"',
              l3,
              c3));
      final c = compile('''
YesNo ::= yes ; no.
Card ::= card(Integer, YesNo?).
procedure (Card)*see(Integer?, YesNo).
(card(V?, A))*see(V, A?).
''');
      expect(c.widgets['Card'],
          "form(card, [field('Integer', shown), field('YesNo', buttons([yes, no]))])");
    });
  });

  // vGLP 092c9fe, Definition "Volitional Procedure, Interactive Type": "a
  // named type in it is recursive only if it has no mode inversion", and the
  // paragraph after it: "A speech act forwarded with its provenance is signed
  // again at each forward, so its type is recursive, and a request to
  // forward it carries it.  With no mode inversion, a recursive type is
  // written whole by the program or whole by the person" (vGLP #14 Cowork,
  // 2026-10-18 11:50 UTC, Udi approved).  A mode inversion is a position
  // marked ? (TGLP, well-typing.tex, Definition "Simple Prefix": "A mode
  // inversion point: any position whose type is marked with ?"), in the
  // type's own definition or in that of a type it reaches.  The widget of a
  // recursive type is finite by a reference back to itself: rec(T, W) binds
  // T to its widget W, within which ref(T) is T again; a field drawn by
  // either is "a field of a recursive type drawn when the person opens it"
  // (Definition "Default Widget").  The runs are elicitation_test.
  group('recursive interactive types with no mode inversion (vGLP 092c9fe)',
      () {
    const speech = '''
SpeechAct ::= speech(Utterance, Key).
Utterance ::= text(String) ; SpeechAct.
''';
    const personWidget = "rec('SpeechAct', form(speech, [field('Utterance', "
        "rec('Utterance', menu([form(text, [field('String', text)]), "
        "form(speech, [field('Utterance', ref('Utterance')), field('Key', "
        "peer)])]))), field('Key', peer)]))";
    const shownWidget = "rec('SpeechAct', form(speech, [field('Utterance', "
        "rec('Utterance', menu([form(text, [field('String', shown)]), "
        "form(speech, [field('Utterance', ref('Utterance')), field('Key', "
        "shown)])]))), field('Key', shown)]))";

    test('a recursive type the person writes, mutual recursion included, is '
        'admitted: its answer is formed by recursion on the type\'s '
        'definition, form_N calling form_N again, and its widget is finite '
        'by rec(T, W) and ref(T)', () {
      final c = compile('''
${speech}procedure (SpeechAct?)*say(SpeechAct).
(S)*say(S?).
''');
      expect(c.widgets['SpeechAct?'], personWidget);
      expect(
          c.source,
          contains('form_speechAct(speech(R1, R2), F?) :- '
              'form_utterance(R1?, F1), form_string(R2?, F2), '
              'join_speechAct_speech_2(F1?, F2?, F).'));
      expect(
          c.source,
          contains('form_utterance(text(R1), F?) :- form_string(R1?, F1), '
              'join_utterance_text_1(F1?, F).'));
      expect(
          c.source,
          contains('form_utterance(speech(R1, R2), F?) :- '
              'form_utterance(R1?, F1), form_string(R2?, F2), '
              'join_utterance_speech_2(F1?, F2?, F).'));
      expect(
          c.source,
          contains('procedure join_utterance_speech_2(Formed(Utterance)?, '
              'Formed(Key)?, Formed(Utterance)).'));
    });

    test('a recursive type the program writes holds no question and is '
        'drawn whole once written, ground, its widget the form of its '
        'definition with each field of the recursive type by rec(T, W) or '
        'ref(T), and the fields shown', () {
      final c = compile('''
${speech}YesNo ::= yes ; no.
Forward ::= forward(SpeechAct, YesNo?).
procedure (Forward)*forward(SpeechAct?, YesNo).
(forward(S?, A))*forward(S, A?).
''');
      expect(
          c.widgets['Forward'],
          "form(forward, [field('SpeechAct', $shownWidget), "
          "field('YesNo', buttons([yes, no]))])");
      expect(
          c.source,
          contains('present_forward(P, forward(H1, H2?), Gs, Gs1?, '
              '[forward(H1?, input(M2?))], D2?) :- ground(P?), ground(H1?) | '));
      expect(c.source, isNot(contains('present_speechAct')));
    });

    test('the program\'s output to its person of a recursive type, Output, '
        'is drawn by the thread of its widget', () {
      final c = compile('''
${speech}Output ::= said(SpeechAct).
procedure (SpeechAct?)*say(Stream(Output)).
(S)*say([said(S?)]) :- ground(S?) | true.
''');
      expect(c.widgets['Output'],
          "thread(form(said, [field('SpeechAct', $shownWidget)]))");
    });

    test('a recursive type with a type parameter, at its instantiation', () {
      final c = compile('''
Tree(X) ::= leaf ; node(Tree(X), X, Tree(X)).
procedure (Tree(Integer)?)*plant(Tree(Integer)).
(T)*plant(T?).
''');
      expect(
          c.widgets['Tree(Integer)?'],
          "rec('Tree(Integer)', menu([button(leaf), form(node, "
          "[field('Tree(Integer)', ref('Tree(Integer)')), field('Integer', "
          "number), field('Tree(Integer)', ref('Tree(Integer)'))])]))");
    });

    test('a recursive type with a mode inversion is refused, the message '
        'naming the type and the inversion: in its own definition, in that '
        'of the type it is recursive through, and inverted twice, back to '
        'the same side', () {
      const own = '''
YesNo ::= yes ; no.
Tree ::= leaf ; node(Tree, YesNo?).
procedure (Tree)*grow(YesNo).
(node(leaf, A))*grow(A?).
''';
      final (l1, c1) = at(own, 'procedure');
      expect(
          () => compile(own),
          refusedAt(
              'The interactive type Tree is refused: the program writes '
              'Tree, a recursive type with a mode inversion, YesNo? in '
              'node(Tree, YesNo?), and a named type in an interactive type '
              '"is recursive only if it has no mode inversion" (vGLP, '
              'Definition "Volitional Procedure, Interactive Type")',
              l1,
              c1));
      const mutual = '''
YesNo ::= yes ; no.
SpeechAct ::= speech(Utterance, Key).
Utterance ::= text(String) ; ask(YesNo?) ; SpeechAct.
procedure (SpeechAct)*say(YesNo).
(speech(ask(A), bob))*say(A?).
''';
      final (l2, c2) = at(mutual, 'procedure');
      expect(
          () => compile(mutual),
          refusedAt(
              'The interactive type SpeechAct is refused: the program writes '
              'SpeechAct, a recursive type with a mode inversion, YesNo? in '
              'ask(YesNo?) of Utterance, and a named type in an interactive '
              'type "is recursive only if it has no mode inversion"',
              l2,
              c2));
      const member = '''
YesNo ::= yes ; no.
SpeechAct ::= speech(Utterance, Key).
Utterance ::= text(String) ; SpeechAct ; YesNo?.
procedure (SpeechAct)*say(YesNo).
(speech(A, bob))*say(A?).
''';
      final (l5, c5) = at(member, 'procedure');
      expect(
          () => compile(member),
          refusedAt(
              'The interactive type SpeechAct is refused: the program writes '
              'SpeechAct, a recursive type with a mode inversion, YesNo?, an '
              'alternative of Utterance, and a named type in an interactive '
              'type "is recursive only if it has no mode inversion"',
              l5,
              c5));
      const twice = '''
Req ::= req(String, Reply?).
Reply ::= reply(String, Req?).
procedure (Req)*request(String?, Reply).
(req(S?, R))*request(S, R?).
''';
      final (l3, c3) = at(twice, 'procedure');
      expect(
          () => compile(twice),
          refusedAt(
              'The interactive type Req is refused: the program writes Req, '
              'a recursive type with a mode inversion, Reply? in req(String, '
              'Reply?), and a named type in an interactive type "is '
              'recursive only if it has no mode inversion"',
              l3,
              c3));
      // The person writes it: refused the same, before the position the
      // program writes inside it is.
      const person = '''
YesNo ::= yes ; no.
Tree ::= leaf ; node(Tree, YesNo?).
procedure (Tree?)*plant(Tree).
(T)*plant(T?).
''';
      final (l4, c4) = at(person, 'procedure');
      expect(
          () => compile(person),
          refusedAt(
              'The interactive type Tree? is refused: the person writes '
              'Tree, a recursive type with a mode inversion, YesNo? in '
              'node(Tree, YesNo?)',
              l4,
              c4));
    });

    test('a Stream or a List under another, reached through a recursive '
        'type, is refused as ever; a List the program writes whose '
        'elements are questions is admitted as ever, no named type of the '
        'recursion clause (Task D)', () {
      const forum = '''
Forum ::= forum(String, List(Forum)).
procedure (Forum?)*post(Forum).
(F)*post(F?).
''';
      final (l, c) = at(forum, 'procedure');
      expect(
          () => compile(forum),
          refusedAt(
              'The interactive type Forum? is refused: the person writes '
              'List(Forum), whose element Forum holds a stream or a list, '
              'and an interactive type has a Stream or a List "never under '
              'another Stream or List" (vGLP, Definition "Volitional '
              'Procedure, Interactive Type")',
              l,
              c));
      const shown = '''
Forum ::= forum(String, List(Forum)).
YesNo ::= yes ; no.
Card ::= card(Forum, YesNo?).
procedure (Card)*see(YesNo).
(card(forum("a", []), A))*see(A?).
''';
      final (l2, c2) = at(shown, 'procedure');
      expect(
          () => compile(shown),
          refusedAt(
              'The interactive type Card is refused: the program writes '
              'List(Forum), whose element Forum holds a stream or a list',
              l2,
              c2));
      final ballot = compile('''
YesNo ::= yes ; no.
procedure (List(YesNo?))*ballots.
(Bs?)*ballots :- none(Bs).
procedure none(List(YesNo?)).
none([]).
''');
      expect(ballot.widgets['List(YesNo?)'], 'thread(buttons([yes, no]))');
    });
  });

  // vGLP #7 Cowork, 2026-10-11 14:31 UTC, item 2: "An alias of a Stream or
  // List, `Lines ::= Stream(String)`, is a named type so built and is NOT
  // refused: it draws as the stream it names, like Date and Key draw by
  // their names."
  group('an alias of a Stream or a List (vGLP #7 Cowork, 2026-10-11 14:31 '
      'UTC, item 2)', () {
    test('draws as the stream it names, and is answered as it, an element '
        'per grant', () {
      final c = compile('''
Lines ::= Stream(String).
procedure (Lines?)*write(Lines).
(Ls)*write(Ls?).
''');
      expect(c.widgets['Lines?'], 'input_box(text)');
      final s = c.source;
      expect(
          s,
          contains('take_lines(formed(V), P, [V? | X1?], _, Gs, Gs1?, Done?) '
              ':- answer_lines(P?, X1, Gs?, Gs1, Done).'));
      expect(s, isNot(contains("form('.'")));
      expect(s, isNot(contains('answer_lines(P, [], ')));
    });

    test('of a List, with its end button, through two names', () {
      final c = compile('''
List(X) ::= [] ; [X | List(X)].
Names ::= List(String).
Roll ::= Names.
procedure (Roll?)*call(Roll).
(R)*call(R?).
''');
      expect(c.widgets['Roll?'], 'input_list(text)');
      expect(
          c.source,
          contains('answer_roll(P, [], [input(_, P1, [end]) | Gs], Gs?, done) '
              ':- P1? =?= P? | true.'));
    });

    // The program's is an alias of a List: an interactive type has "a
    // Stream only at a position the person writes" (vGLP 27bae5d).
    test('a field of a form the person writes, a question of its own; and '
        'one the program writes, a thread', () {
      final c = compile('''
Lines ::= Stream(String).
Notes ::= List(String).
YesNo ::= yes ; no.
Post ::= post(String, Lines).
Feed ::= feed(Notes, YesNo?).
procedure (Post?)*post(Post).
(P)*post(P?).
procedure (Feed)*feed(YesNo).
(feed(["a"], A))*feed(A?).
''');
      expect(c.widgets['Post?'],
          "form(post, [field('String', text), question('Lines', input_box(text))])");
      expect(c.widgets['Feed'],
          "form(feed, [field('Notes', thread), field('YesNo', buttons([yes, no]))])");
    });
  });

  group('Task B (3): a stream or a list inside a form the person writes', () {
    const post = '''
List(X) ::= [] ; [X | List(X)].
Post ::= post(String, Stream(String)) ; tags(List(Constant)) ; quit.
procedure (Post?)*poster(Post).
(P)*poster(P?).
''';

    test('is a question of its own, drawn under the form: question(L, W), and '
        'no input_box as a field', () {
      final c = compile(post);
      expect(
          c.widgets['Post?'],
          "menu([form(post, [field('String', text), "
          "question('Stream(String)', input_box(text))]), "
          "form(tags, [question('List(Constant)', input_list(text))]), "
          'button(quit)])');
      expect(c.widgets['Post?'], isNot(contains("field('Stream(String)'")));
    });

    test('the form\'s answer carries a fresh variable there, answered from '
        'the grants that follow at its own position, and the construct is '
        'drawn again with the answer', () {
      final s = compile(post).source;
      expect(
          s,
          contains('construct(Id, post_r(X?), Gs, Ds?) :- '
              'answer_post([], X, Gs1?, _, Vs, Done), run_post_r(Id?, menu('));
      expect(s, contains('[input([]) | Vs?], Done?, Gs?, Gs1, Ds).'));
      // Formed with [] there, not from the input.
      expect(
          s,
          contains('form_post(post(R1, _), F?) :- form_string(R1?, F1), '
              'join_post_post_2(F1?, F).'));
      expect(s, contains('join_post_post_2(formed(X1), formed(post(X1?, []))).'));
      expect(s, contains('form_post(tags(_), formed(tags([]))).'));
      expect(
          s,
          contains('take_post(formed(V), P, X?, _, Gs, Gs1?, [W?], Done?) :- '
              'open_post(V?, P?, X, Gs?, Gs1, W, Done).'));
      expect(
          s,
          contains('open_post(post(H1, _), P, post(H1?, Y2?), Gs, Gs1?, '
              'post(H1?, input(M2?)), D2?) :- ground(P?), ground(H1?) | '
              'path(P?, 2, M2), path(P?, 2, Q2), '
              'answer_stream_string(Q2?, Y2, Gs?, Gs1, D2).'));
      expect(
          s,
          contains('open_post(tags(_), P, tags(Y1?), Gs, Gs1?, '
              'tags(input(M1?)), D1?) :- ground(P?) | path(P?, 1, M1), '
              'path(P?, 1, Q1), answer_list_constant(Q1?, Y1, Gs?, Gs1, D1).'));
      expect(
          s,
          contains('open_post(V, _, X?, Gs, Gs?, W?, done) :- ground(V?) | '
              'X = V?, W = V?.'));
    });

    test('in a form inside the form, at the path down to it', () {
      final c = compile('''
List(X) ::= [] ; [X | List(X)].
Wrap ::= wrap(Integer, List(Integer)).
Order ::= order(Integer, Wrap).
procedure (Order?)*order(Order).
(O)*order(O?).
''');
      expect(
          c.widgets['Order?'],
          "form(order, [field('Integer', number), field('Wrap', form(wrap, "
          "[field('Integer', number), question('List(Integer)', "
          'input_list(number))]))])');
      expect(
          c.source,
          contains('open_order(order(H1, H2), P, order(H1?, X2?), Gs, Gs1?, '
              'order(H1?, V2?), D2?) :- ground(H1?) | path(P?, 2, Q2), '
              'open_wrap(H2?, Q2?, X2, Gs?, Gs1, V2, D2).'));
    });

    test('in a question of a structure the program writes, drawn again once '
        'answered', () {
      final s = compile('''
Peer ::= Constant.
Reply ::= reply(String, Stream(String)).
Card ::= card(Peer, Reply?).
procedure (Card)*respond(Reply).
(card(bob, R))*respond(R?).
''').source;
      expect(
          s,
          contains('present_card(P, card(H1, H2?), Gs, Gs1?, Vs?, D2?) :- '
              'ground(P?), ground(H1?) | '
              'path(P?, 2, M2), path(P?, 2, Q2), '
              'answer_reply(Q2?, H2, Gs?, Gs1, W2, D2), '
              'start_card_card_2([H1?], [input(M2?) | W2?], Vs).'));
    });

    test('is refused in an element of a stream or a list, whose elements '
        'share one position, a stream under a stream (vGLP #7 Cowork, '
        '2026-10-11 14:31 UTC, item 2)', () {
      const src = '''
Req ::= post(String, Stream(String)).
procedure (Stream(Req)?)*agent(Stream(Req)).
(Rs)*agent(Rs?).
''';
      final (l, c) = at(src, 'procedure');
      expect(
          () => compile(src),
          refusedAt(
              'The interactive type Stream(Req)? is refused: the person '
              'writes Stream(Req), whose element Req holds a stream or a '
              'list, and an interactive type has a Stream or a List "never '
              'under another Stream or List"',
              l,
              c));
    });
  });

  group('Task B (4): a position of type Constant or Module draws a text field',
      () {
    test('as String does', () {
      final c = compile('''
Tag ::= tag(Constant, Module, String).
procedure (Tag?)*tag(Tag).
(T)*tag(T?).
''');
      expect(
          c.widgets['Tag?'],
          "form(tag, [field('Constant', text), field('Module', text), "
          "field('String', text)])");
    });
  });

  // A tuple the program writes: "a form with one field per argument, each
  // labelled by the name of its declared type", and "a value the program
  // writes: shown and not edited" (vGLP, Definition "Widget Declaration,
  // Default Widget"); a tuple inside it a form of its own, by the induction
  // of Proposition "Default Widgets" (vGLP #8 Cowork, 2026-10-13 08:15 UTC,
  // item b).
  group('a tuple the program writes is a form of shown fields, each labelled',
      () {
    test('coins\' card: the offer, its lot and its coins, each field '
        'labelled by its declared type', () {
      final c = compile('''
YesNo ::= yes ; no.
Coin ::= coin(Key, Integer).
Lot ::= lot(Key, Integer).
Offer ::= offer(Key, Lot, List(Coin)).
Card ::= card(Offer, YesNo?).
procedure (Card)*see(Offer?, YesNo).
(card(O?, A))*see(O, A?).
''');
      expect(
          c.widgets['Card'],
          "form(card, [field('Offer', form(offer, [field('Key', shown), "
          "field('Lot', form(lot, [field('Key', shown), field('Integer', "
          "shown)])), field('List(Coin)', thread(form(coin, "
          "[field('Key', shown), field('Integer', shown)])))])), "
          "field('YesNo', buttons([yes, no]))])");
    });

    test('a union the program writes is a menu, each alternative by its '
        'widget; one of constants and primitives alone stays shown', () {
      final c = compile('''
YesNo ::= yes ; no.
Kind ::= big ; small.
Item ::= coin(Key, Integer) ; bond(Key, Integer, Integer) ; none.
Offer ::= offer(Kind, Item).
Card ::= card(Offer, YesNo?).
procedure (Card)*see(Offer?, YesNo).
(card(O?, A))*see(O, A?).
''');
      expect(
          c.widgets['Card'],
          "form(card, [field('Offer', form(offer, [field('Kind', shown), "
          "field('Item', menu([form(coin, [field('Key', shown), "
          "field('Integer', shown)]), form(bond, [field('Key', shown), "
          "field('Integer', shown), field('Integer', shown)]), shown]))])), "
          "field('YesNo', buttons([yes, no]))])");
    });

    test('a form the person writes is labelled as before', () {
      final c = compile('''
Lot ::= lot(Key, Integer).
Swap ::= swap(Key, Lot).
procedure (Swap?)*ask(Swap).
(S)*ask(S?).
''');
      expect(
          c.widgets['Swap?'],
          "form(swap, [field('Key', peer), field('Lot', form(lot, "
          "[field('Key', peer), field('Integer', number)]))])");
    });
  });

  group('Task B (5): a position of type Key, or of a type defined as Key, '
      'draws a peer field, whatever its name', () {
    test('Key, Issuer ::= Key and Owner ::= Issuer; a String is a text field',
        () {
      final c = compile('''
Issuer ::= Key.
Owner ::= Issuer.
Name ::= String.
Lot ::= lot(Key, Issuer, Owner, Name, Integer).
procedure (Lot?)*lot(Lot).
(L)*lot(L?).
procedure (Key?)*key(Key).
(K)*key(K?).
''');
      expect(
          c.widgets['Lot?'],
          "form(lot, [field('Key', peer), field('Issuer', peer), "
          "field('Owner', peer), field('Name', text), field('Integer', "
          'number)])');
      expect(c.widgets['Key?'], 'peer');
    });
  });

  group('Task B (6): a form field is labelled by the name of its declared '
      'type', () {
    test('in a form the person writes and in one the program writes', () {
      final c = compile('''
Peer ::= Constant.
Date ::= Integer.
YesNo ::= yes ; no.
Pay ::= pay(Peer, Integer, Date, Real).
Offer ::= offer(Peer, List(Integer), YesNo?).
procedure (Pay?)*pay(Pay).
(P)*pay(P?).
procedure (Offer)*offer(YesNo).
(offer(bob, [1, 2], A))*offer(A?).
''');
      // Date ::= Integer, a number field, labelled Date (vGLP #18 Cowork,
      // Code_inbox 2026-10-20 21:00 UTC: "drop the Date case").
      expect(
          c.widgets['Pay?'],
          "form(pay, [field('Peer', peer), field('Integer', number), "
          "field('Date', number), field('Real', number)])");
      expect(
          c.widgets['Offer'],
          "form(offer, [field('Peer', shown), field('List(Integer)', "
          "thread), field('YesNo', buttons([yes, no]))])");
    });
  });

  group('a string in the compiled program', () {
    // One string constant, 'x' and "x" one value and '"x"' the
    // three-character string, printed by GLP's printer in its one canonical
    // form, single-quoted and bare where the lexer reads it so, the
    // double-quoted form read and never printed (GLP-Spec appendix-lp.tex,
    // Definition "Logic Programs Syntax"; vGLP #5 Cowork, 2026-10-07 20:01
    // UTC, item 2): in the program's types and clauses, in the construct
    // process's buttons and formers, and in the module read back.
    const choice = '''
Choice ::= 'Yes please' ; "no thanks" ; '"x"'.
procedure (Choice?)*pick(String).
('Yes please')*pick('"x"').
("no thanks")*pick("x").
''';

    test('is printed in its one canonical form', () {
      final s = compile(choice).source;
      expect(s, contains("Choice ::= 'Yes please' ; 'no thanks' ; '\"x\"'."));
      expect(s, contains("pick1('\"x\"', 'Yes please', [])."));
      expect(s, contains("pick1(x, 'no thanks', [])."));
      expect(s, contains("form_choice('no thanks', formed('no thanks'))."));
      expect(s, contains("form_choice('\"x\"', formed('\"x\"'))."));
      expect(s, isNot(contains('"no thanks"')));
      expect(s, isNot(contains('pick1("x"')));
    });

    test('its default widget names its constants so', () {
      expect(compile(choice).widgets['Choice?'],
          "buttons(['Yes please', 'no thanks', '\"x\"'])");
    });

    test('reads back as the same string', () {
      final m = compile(choice).module;
      final pick1 = m.procedures.singleWhere((p) => p.name == 'pick1');
      expect([
        for (final c in pick1.clauses)
          [for (final a in c.head.args.take(2)) (a as ConstTerm).value]
      ], [
        ['"x"', 'Yes please'],
        ['x', 'no thanks'],
      ]);
    });
  });

  // vGLP, Definition "Answer" ("a writer W_j at each outermost position the
  // program writes"); Section 6.3, "The construct process" ("it holds the
  // readers of the new variables at the positions the program writes"; "again
  // as output arrives inside the person's answers, each position there not
  // yet written whole drawn as pending"; the view type, "S ; pending(Path)");
  // Proposition "Default Widgets", its proof ("a fresh writer at a position
  // the program writes, which the form shows and does not edit"); vGLP #24,
  // Code_inbox.md, 2026-11-07 22:27 UTC, 19:39 item 1.
  group('a position the program writes inside one the person writes', () {
    const order = '''
Reply ::= done.
Order ::= order(Integer, Reply?).
procedure (Order?)*order(Order).
(O)*order(O?).
''';
    test('the form shows it and does not edit it: a field drawn shown', () {
      expect(compile(order).source,
          contains("form(order, [field('Integer', number), "
              "field('Reply', shown)])"));
    });

    test('the former forms a skeleton, hole where the program writes, the '
        'raw input of the question of its type', () {
      final s = compile(order).source;
      expect(s, contains('View_hole ::= hole.'));
      expect(s, contains('View_skel_order ::= order(Integer, View_hole).'));
      expect(s, contains('form_order(order(R1, _), F?) :- '));
      expect(s, contains('join_order_order_2(formed(X1), '
          'formed(order(X1?, hole))).'));
      expect(s, matches(RegExp(r'Drawn ::= [^\n]*View_skel_order')));
    });

    test('the answer holds a fresh writer there, whose reader the construct '
        'holds, drawn pending until written whole and as written after', () {
      final s = compile(order).source;
      expect(s, contains('View_pending_reply ::= Reply ; pending(Path).'));
      expect(s, contains('View_written_order ::= order(Questioned(Integer), '
          'View_pending_reply).'));
      expect(s, contains('fill_order(order(H1, hole), P, order(H1?, W2), '
          'Vs?) :- ground(H1?) | path(P?, 2, Q2), pend_reply(W2?, Q2?, S2), '
          'comb_order_order_2(S2?, H1?, Vs).'));
      expect(s, contains('pend_reply(W, Q, [pending(Q?) | Vs?]) :- '
          'pend_reply_whole(W?, Vs).'));
      expect(s, contains('pend_reply_whole(W, [W?]) :- ground(W?) | true.'));
      expect(s, contains('take_order(formed(V), P, X?, _, Gs, Gs?, Vs?, '
          'done) :- fill_order(V?, P?, X, Vs).'));
      expect(s, contains('answer_order([], X, Gs1?, _, Vs, Done)'));
      expect(s, contains('[input([]) | Vs?], Done?, Gs?, Gs1, Ds)'));
    });

    test('a stream the person writes whose element holds one, the chat of '
        'Section 3: drawn as its elements answered, then its open tail', () {
      final s = compile('''
Peer ::= Key.
Status ::= sent.
Line ::= line(String, Status?).
Msg ::= msg(Peer, String).
procedure (Stream(Line)?)*chat(Peer?, Stream(Msg)).
(Ls)*chat(Peer, Out?) :- ground(Peer?) |
    send_all(Peer?, Ls?, Out).

procedure send_all(Peer?, Stream(Line)?, Stream(Msg)).
send_all(Peer, [line(Text, sent)|Ls], [msg(Peer?, Text?)|Out?]) :-
    ground(Peer?) | send_all(Peer?, Ls?, Out).
send_all(_, [], []).
''').source;
      expect(s, contains('View_answered_stream_line ::= input(Path) ; '
          '[Questioned(View_written_line) | View_answered_stream_line].'));
      expect(s, contains("input_box(form(line, [field('String', text), "
          "field('Status', shown)]))"));
      expect(s, contains('ans_stream_line([], [], X, Gs1?, _, Vs, Done)'));
      expect(s, contains('ans_stream_line(P, C, X?, Gs, Gs1?, '
          '[input(P?) | Vs?], Done?) :- ground(P?) | '));
      expect(s, contains('ans_stream_line_take(formed(V), P, C, [X1? | X2?], '
          '_, Gs, Gs1?, Vs?, Done?) :- ground(C?) | path(C?, 1, C1), '
          'path(C?, 2, C2), fill_line(V?, C1?, X1, Es), '
          'ans_stream_line(P?, C2?, X2, Gs?, Gs1, Ts, Done), '
          'ans_stream_line_cons(Es?, Ts?, Vs).'));
    });
  });

  // vGLP 27bae5d, Definition "Volitional Procedure, Interactive Type": "a
  // Stream only at a position the person writes" (vGLP #24, Code_inbox.md,
  // 2026-11-07 22:27 UTC, 19:39 item 3).
  group('a Stream only at a position the person writes', () {
    test('a Stream the program writes is refused, the clause quoted', () {
      const feed = '''
YesNo ::= yes ; no.
Feed ::= feed(Stream(String), YesNo?).
procedure (Feed)*feed(YesNo).
(feed(["a"], A))*feed(A?).
''';
      final (l, c) = at(feed, 'procedure');
      expect(
          () => compile(feed),
          refusedAt(
              'The interactive type Feed is refused: the program writes '
              'Stream(String), a Stream, and an interactive type has "a '
              'Stream only at a position the person writes" (vGLP, '
              'Definition "Volitional Procedure, Interactive Type")',
              l,
              c));
    });

    test('a List the program writes is admitted, and a Stream the person '
        'writes', () {
      final c = compile('''
YesNo ::= yes ; no.
Feed ::= feed(List(String), Stream(String)?).
procedure (Feed)*feed(Stream(String)).
(feed(["a"], Ls))*feed(Ls?).
''');
      expect(c.widgets['Feed'],
          "form(feed, [field('List(String)', thread), "
          "field('Stream(String)', input_box(text))])");
    });
  });

  group('what is not built', () {
    test('a position the program writes inside the person\'s answer that '
        'holds a question', () {
      expect(() => compile('''
Box ::= box(Integer?).
Order ::= order(Integer, Box?).
procedure (Order?)*order(Order).
(O)*order(O?).
'''), refused('holds a question'));
    });

    test('an answer holding both a position the program writes and a stream '
        'of its own', () {
      expect(() => compile('''
Reply ::= done.
Order ::= order(Stream(String), Reply?).
procedure (Order?)*order(Order).
(O)*order(O?).
'''), refused('holds both a position the program writes and a stream or a '
          'list of its own'));
    });

    test('an answer inside the program\'s output holding a position the '
        'program writes', () {
      expect(() => compile('''
Peer ::= Constant.
Reply ::= done.
Order ::= order(Integer, Reply?).
Card ::= card(Peer, Order?).
procedure (Card)*ask(Peer?).
(card(P, _))*ask(P).
'''), refused('which an answer inside the program\'s output does not carry'));
    });

    test('a position the person writes of a type parameter: refused '
        'outright since vGLP #7 Cowork, 2026-10-11 14:31 UTC, item 1 (the '
        'flat types above)', () {
      expect(() => compile('''
Box(X) ::= box(X).
procedure(X) (Box(X)?)*take(X).
(box(V))*take(V?).
'''), refusedAt('the person writes a position of type X, a type parameter',
          2, 1));
    });
  });

  // vGLP #8 Cowork, 2026-10-11 15:47 UTC, item 2, Task D: "A stream or list
  // the program writes whose elements hold questions, as the paper has it:
  // Present hands the person each element with the writers inside it
  // (Definition "vmaGLP Transition System"), each such writer a question
  // (Definition "Question"), drawn by Definition "Widget Declaration" (a
  // stream the program writes: a list or a thread; a question by the widget
  // of its type).  Draw each element as it is presented and take the
  // answers to its questions as any grant."  Not built until then, refused
  // as "a stream the program writes whose elements hold questions".  The
  // runs are elicitation_test's and glp_multiagent's bridge_test's, on
  // programs/tests/vglp/cards.
  group('Task D: a stream or a list the program writes whose elements hold '
      'questions', () {
    test('is built: its widget a thread of the element type\'s widget, each '
        'element presented at its own position, the stream drawn once '
        'written whole, the element of a list cell at P with 1 at its end '
        'and its tail at P with 2', () {
      final c = compile('''
YesNo ::= yes ; no.
Card ::= card(Integer, YesNo?).
procedure (List(Card))*cards.
(Cs?)*cards :- deal(Cs).
procedure deal(List(Card)).
deal([]).
''');
      const card = "form(card, [field('Integer', shown), field('YesNo', "
          'buttons([yes, no]))])';
      expect(c.widgets['List(Card)'], 'thread($card)');
      final s = c.source;
      expect(
          s,
          contains('construct(Id, list_card_w(X), Gs, Ds?) :- '
              'present_list_card([], X?, Gs1?, _, Vs, Done), '
              'run_list_card_w(Id?, thread($card), Vs?, Done?, Gs?, Gs1, '
              'Ds).'));
      // The views, the elements': a cell as it is written; [] for the
      // stream closed.  An unwritten tail is not drawn as [], nor are the
      // elements before it: the stream is drawn once written whole, closed
      // (vGLP, Section 6.3, "The construct process": "once every reader in
      // the output it holds is assigned").
      expect(
          s,
          contains('present_list_card(P, [X | Xs], Gs, Gs1?, Vs?, Done?) :- '
              'present_list_card_cell(P?, X?, Xs?, Gs?, Gs1, Vs, Done).'));
      expect(s,
          contains('present_list_card(_, [], Gs, Gs?, [[]], done).'));
      expect(s, isNot(contains('present_list_card_tail')));
      expect(s, isNot(contains('[[] | Vs?]')));
      // Each element presented at P with 1 at its end, its tail at P with
      // 2, the grants it does not take passed on to those after it, and the
      // cell drawn again as its element's view or its tail's changes.
      expect(
          s,
          contains('present_list_card_cell(P, X, Xs, Gs, Gs2?, Vs?, Done?) '
              ':- ground(P?) | path(P?, 1, Q1), '
              'present_card(Q1?, X?, Gs?, Gs1, V1, D1), path(P?, 2, Q2), '
              'present_list_card(Q2?, Xs?, Gs1?, Gs2, V2, D2), '
              'cons_views(V1?, V2?, Vs), all_done([D1?, D2?], Done).'));
      expect(s, isNot(contains('ref(')));
      expect(s, isNot(contains('append_one')));
    });

    test('as an argument of a tuple, a List: the form\'s field a thread, the '
        'tuple\'s views combined as its list\'s change', () {
      final c = compile('''
YesNo ::= yes ; no.
Card ::= card(Integer, YesNo?).
List(X) ::= [] ; [X | List(X)].
Panel ::= panel(List(Card)).
procedure (Panel)*show(YesNo, YesNo).
(panel([card(1, A1), card(2, A2)]))*show(A1?, A2?).
''');
      expect(
          c.widgets['Panel'],
          "form(panel, [field('List(Card)', thread(form(card, "
          "[field('Integer', shown), field('YesNo', buttons([yes, no]))])))])");
      expect(
          c.source,
          contains('present_panel(P, panel(H1), Gs, Gs1?, Vs?, D1?) :- '
              'path(P?, 1, Q1), present_list_card(Q1?, H1?, Gs?, Gs1, V1, '
              'D1), start_panel_panel_1(V1?, Vs).'));
    });

    test('an element that is itself a question: the program hands the person '
        'its writer, marked input(P) in the view and answered there', () {
      final c = compile('''
YesNo ::= yes ; no.
procedure (List(YesNo?))*ballot(YesNo, YesNo).
([A1, A2])*ballot(A1?, A2?).
''');
      expect(c.widgets['List(YesNo?)'], 'thread(buttons([yes, no]))');
      expect(
          c.source,
          contains('present_list_yesNo(P, [X? | Xs], Gs, Gs1?, Vs?, '
              'Done?) :- present_list_yesNo_cell(P?, X, Xs?, Gs?, Gs1, Vs, '
              'Done).'));
      expect(
          c.source,
          contains('present_list_yesNo_cell(P, X?, Xs, Gs, Gs2?, Vs?, '
              'Done?) :- ground(P?) | path(P?, 1, M1), '
              'path(P?, 1, Q1), answer_yesNo(Q1?, X, Gs?, Gs1, D1), '
              'path(P?, 2, Q2), present_list_yesNo(Q2?, Xs?, Gs1?, Gs2, V2, '
              'D2), cons_views([input(M1?)], V2?, Vs), all_done([D1?, D2?], '
              'Done).'));
    });

    test('an element holding a stream or a list is refused, the type not '
        'flat', () {
      const src = '''
YesNo ::= yes ; no.
Ballot ::= ballot(Stream(YesNo?)).
procedure (List(Ballot))*ballots.
(Bs?)*ballots :- none(Bs).
procedure none(List(Ballot)).
none([]).
''';
      final (l, c) = at(src, 'procedure (List');
      expect(
          () => compile(src),
          refusedAt(
              'The interactive type List(Ballot) is refused: the program '
              'writes List(Ballot), whose element Ballot holds a stream or '
              'a list, holding a question, and an interactive type has a '
              'Stream or a List "never under another Stream or List"',
              l,
              c));
    });
  });

  group('widget declarations, T =::= W', () {
    test('are read from the source text, which GLP\'s lexer could not read '
        'with them, and the source is in the paper\'s syntax', () {
      const text = '''
YesNo ::= yes ; no.
YesNo? =::= toggle.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
''';
      expect(isPaperSyntaxSource(text), isTrue);
      final w = extractWidgetDeclarations(text);
      expect(w.byModedType, {'YesNo?': 'toggle'});
      expect(w.stripped.split('\n'), hasLength(text.split('\n').length));
      expect(w.stripped, isNot(contains('=::=')));
    });

    // "It is drawn with the default widget of its type beside its name, from
    // which it reads the type's constructors" (vGLP 92e6d3b, Section 6.2, the
    // paragraph after Proposition "Default Widgets"); "for a declared widget,
    // the term named(W, D) of the name W its declaration gives and the
    // default widget D of its type" (Section 6.3); the construct process
    // draws "named(W', D) where a declaration names it W', D the default
    // widget of T" (the appendix of proofs).
    test('name the widget of a question of their moded type, in its mode, '
        'at the interactive type and below it, each drawn as named(W, D), D '
        'the default widget of the type', () {
      final c = compile('''
Peer ::= Constant.
YesNo ::= yes ; no.
Card ::= card(Peer, YesNo?).
Card =::= inbox_card.
YesNo? =::= toggle.
procedure (Card)*respond(YesNo).
(card(bob, A))*respond(A?).
procedure (Pair)*both(YesNo, YesNo).
(pair(A, B))*both(A?, B?).
Pair ::= pair(YesNo?, YesNo?).
''');
      const toggle = 'named(toggle, buttons([yes, no]))';
      expect(c.widgets['Card'],
          "named(inbox_card, form(card, [field('Peer', shown), "
          "field('YesNo', $toggle)]))");
      expect(c.widgets['Pair'],
          "form(pair, [field('YesNo', $toggle), field('YesNo', $toggle)])");
      // The construct process draws the same term.
      expect(
          c.source,
          contains("run_card_w(Id?, named(inbox_card, form(card, "
              "[field('Peer', shown), field('YesNo', $toggle)])), "));
    });

    test('where none names it, the default widget is drawn as before', () {
      final c = compile('''
YesNo ::= yes ; no.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
''');
      expect(c.widgets['YesNo?'], 'buttons([yes, no])');
      expect(c.source, isNot(contains('named(')));
    });

    test('a declared recursive type: named(W, rec(T, D)), each occurrence of '
        'it within named(W, ref(T)), every widget of the type named', () {
      final c = compile('''
Tree ::= leaf ; node(Tree, Tree).
Tree? =::= tree_editor.
procedure (Tree?)*plant(Tree).
(T)*plant(T?).
''');
      const inner = "named(tree_editor, ref('Tree'))";
      expect(
          c.widgets['Tree?'],
          "named(tree_editor, rec('Tree', menu([button(leaf), form(node, "
          "[field('Tree', $inner), field('Tree', $inner)])])))");
    });

    test('a declaration for the other mode does not apply', () {
      final c = compile('''
YesNo ::= yes ; no.
YesNo =::= lamp.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
''');
      expect(c.widgets['YesNo?'], 'buttons([yes, no])');
    });

    test('a quoted atom names a widget too', () {
      final c = compile('''
YesNo ::= yes ; no.
YesNo? =::= 'Big buttons'.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
''');
      expect(c.widgets['YesNo?'], "named('Big buttons', buttons([yes, no]))");
    });

    test('a double-quoted string names the same widget as the quoted name', () {
      // 'x' and "x" are two spellings of one string (GLP-Spec
      // appendix-lp.tex, Definition "Logic Programs Syntax").
      String widget(String w) => compile('''
YesNo ::= yes ; no.
YesNo? =::= $w.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
''').widgets['YesNo?']!;
      expect(widget('"Big buttons"'), "named('Big buttons', buttons([yes, no]))");
      expect(widget('"toggle"'), 'named(toggle, buttons([yes, no]))');
      expect(widget('"toggle"'), widget("'toggle'"));
    });

    // "A label is the same for every question of its type ... so the
    // compiler writes it into the widget declaration it prints for that
    // type, and a widget term carries a label beside each constructor of
    // Definition Default Widget.  A construct family draws the label it is
    // given, and the name of the type where it is given none" (vGLP 1126f4f,
    // Section 6.2, "The words a platform shows").
    test('a declaration labels the constructors and the places of its type, '
        'and the widget term carries each label beside its constructor', () {
      final c = compile('''
Peer ::= Key.
Speech ::= speech(String, Peer).
Act ::= meet(Peer, Peer) ; send(Peer, Speech) ; leave(Peer).
YesNo ::= yes ; no.
Ask ::= ask(Act?).
Ask =::= social_menu([label(meet, "Meet"), label(send, "Send"), label(send, 2, "text"), label(yes, "Accept")]).
YesNo? =::= approval_sentence([label(yes, "Accept")]).
procedure (Ask)*request(Integer?).
(ask(_))*request(_).
procedure (YesNo?)*approve(Integer?).
(yes)*approve(_).
''');
      expect(
          c.widgets['Ask'],
          "named(social_menu, form(ask, [field('Act', menu(["
          "label('Meet', form(meet, [field('Peer', peer), field('Peer', peer)])), "
          "label('Send', form(send, [field('Peer', peer), field(text, "
          "form(speech, [field('String', text), field('Peer', peer)]))])), "
          "form(leave, [field('Peer', peer)])]))]))");
      expect(c.widgets['YesNo?'],
          "named(approval_sentence, buttons([label('Accept', yes), no]))");
    });

    test('a place the constraint determines, calc(P, E, K) in the seventh list, '
        'read and printed again, E arithmetic or a function the owner of a '
        'value type gives (compiler README, 43, 44; Audit #151, #157)', () {
      const w = 'social_menu([button("Pass", [act(pass, 1, [1], [], [2], '
          '[field(4, "votes", number)], '
          '[calc(5, mul(at(4), lit(2)), num), calc(6, minus(plus(at(4), lit(1)), at(2)), num), '
          'calc(7, fn(after, [at(3), at(2)]), const), calc(8, fn(first, []), const)], '
          '[at(1), say(" passes.")])])])';
      final d = DeclaredWidget.parse(w);
      expect(DeclaredWidget.parse(d.source).source, d.source);
      final a = d.buttons.single.acts.single;
      expect([for (final x in a.same) x.kind], ['calc', 'calc', 'calc', 'calc']);
      expect(a.same[0].source, 'calc(5, mul(at(4), lit(2)), num)');
      expect(a.same[1].source, 'calc(6, minus(plus(at(4), lit(1)), at(2)), num)');
      expect(a.same[2].source, 'calc(7, fn(after, [at(3), at(2)]), const)');
      expect(a.same[3].source, 'calc(8, fn(first, []), const)');
      expect(DeclaredWidget.parse(w.replaceFirst('lit(2)', 'lit(x)')).buttons,
          isEmpty);
      expect(DeclaredWidget.parse(w.replaceFirst(', num)', ', real)')).buttons,
          isEmpty);
      expect(
          DeclaredWidget.parse(
                  w.replaceFirst('calc(5, mul(at(4), lit(2)), num)', 'calc(5, mul(at(4), lit(2)))'))
              .buttons,
          isEmpty);
    });

    test('a declaration of buttons: the widget term carries it whole, and a '
        'label beside each schema and field its buttons name (compiler '
        'README, 6)', () {
      const w = 'social_menu([button("Send", [act(send, 1, [1, 2, 4], '
          '[req(identity, []), req(knows, [at(2)]), forb(friend, [any, at(2)]), '
          'req(member, [grp(1, 3)]), unless(blocked, [at(2)]), '
          'proved(identity, [], knows, [at(4)])], [2, 3], '
          '[field(4, "person", person), field(5, "text", text)], '
          '[same(1, 4)], [at(1), say(" sends.")])])])';
      // The widget term's types, as the platform prints them beside its
      // request type (vGLP 0eeea71, Section 5.4: the compiler types the term
      // "by type declarations it prints with the platform"; cvac.glp,
      // widget_lines): T's alternative social_menu(List(MenuEntry)).
      final c = compile('''
RequestMenu ::= social_menu(List(MenuEntry)).
MenuEntry ::= button(String, List(MenuAct)) ; label(Constant, String) ; label(Constant, Integer, String).
MenuAct ::= act(Constant, Integer, List(Integer), List(MenuCond), List(Integer), List(MenuField), List(MenuCond), List(MenuWord)).
MenuCond ::= req(Constant, List(MenuCondArg)) ; forb(Constant, List(MenuCondArg)) ; unless(Constant, List(MenuCondArg)) ; proved(Constant, List(Constant), Constant, List(MenuCondArg)) ; same(Integer, Integer).
MenuCondArg ::= at(Integer) ; grp(Integer, Integer) ; any.
MenuField ::= field(Integer, String, MenuFieldType).
MenuFieldType ::= person ; key ; agent ; text ; number.
MenuWord ::= say(String) ; at(Integer).
Peer ::= Key.
Act ::= send(Peer, Peer, String, Peer, String) ; leave(Peer).
Ask ::= ask(Act?).
Ask =::= $w.
procedure (Ask)*request(Integer?).
(ask(_))*request(_).
''');
      final d = DeclaredWidget.parse(w);
      expect(DeclaredWidget.parse(d.source).source, d.source);
      expect(d.name, 'social_menu');
      expect(d.drawnAs, d.source);
      final a = d.buttons.single.acts.single;
      expect(a.schema, 'send');
      expect(a.proposer, 1);
      expect(a.binds, [2, 3]);
      expect([for (final f in a.fields) (f.place, f.label, f.type)],
          [(4, 'person', 'person'), (5, 'text', 'text')]);
      expect([for (final x in a.pre) x.kind],
          ['req', 'req', 'forb', 'req', 'unless', 'proved']);
      expect(a.pre[2].args, [null, 2]);
      expect(a.pre[3].args, [(1, 3)]);
      expect(a.same.single.args, [1, 4]);
      expect(a.text, [1, ' sends.']);
      expect(
          c.widgets['Ask'],
          allOf(
              startsWith("named(social_menu([button("),
              contains("label('Send', form(send, [field('Peer', peer), "
                  "field('Peer', peer), field('String', text), "
                  "field(person, peer), field(text, text)]))")));
    });

    // vGLP #35, Code_inbox.md, 2026-11-26 01:20 UTC, (1): a compound value
    // in an atom the act requires is a condition argument cmp(F, As), as
    // Redeem bond's req(note, [at(2), cmp(bond, [at(3)]), at(4)]).
    test('a condition argument cmp(F, As) names a compound value and the '
        'places of its arguments, and prints again as it was read', () {
      const w = 'social_menu([button("Redeem bond", [act(redeem_bond, 1, '
          '[1, 2, 3, 4, 5], [req(note, [at(2), cmp(bond, [at(3)]), at(4)]), '
          'req(owes, [cmp(pair, [cmp(bond, [any]), at(5)])])], [2, 4], '
          '[], [], [at(1), say(" redeems.")])])])';
      final d = DeclaredWidget.parse(w);
      expect(DeclaredWidget.parse(d.source).source, d.source);
      final a = d.buttons.single.acts.single;
      final r = a.pre[0].args;
      expect(r[0], 2);
      expect(r[2], 4);
      final b = r[1] as CmpArg;
      expect(b.functor, 'bond');
      expect(b.args, [3]);
      expect(b.places.toList(), [3]);
      expect(b.hasAny, isFalse);
      final q = a.pre[1].args.single as CmpArg;
      expect(q.places.toList(), [5]);
      expect(q.hasAny, isTrue);
      expect(d.source, contains('cmp(bond, [at(3)])'));
      expect(d.source, contains('cmp(pair, [cmp(bond, [any]), at(5)])'));
    });

    // vGLP 668df7d, Section 6.3, the paragraph after the construct process:
    // "the term W' a widget declaration names is a name or a name applied to
    // arguments ...; the compilation forms the union of the three, the
    // parameter T of the program's person channel"; vGLP 0eeea71, Section
    // 5.4: the compiler types the request widget's term "by type declarations
    // it prints with the platform".
    test('a widget term is an alternative of T: a name as itself, a name '
        'applied to arguments by the type in scope declaring it; one no type '
        'declares is refused', () {
      const types = '''
RequestMenu ::= social_menu(List(MenuEntry)).
MenuEntry ::= button(String, List(MenuAct)) ; label(Constant, String) ; label(Constant, Integer, String).
MenuAct ::= act(Constant, Integer, List(Integer), List(MenuCond), List(Integer), List(MenuField), List(MenuCond), List(MenuWord)).
MenuCond ::= req(Constant, List(MenuCondArg)) ; forb(Constant, List(MenuCondArg)) ; unless(Constant, List(MenuCondArg)) ; proved(Constant, List(Constant), Constant, List(MenuCondArg)) ; same(Integer, Integer).
MenuCondArg ::= at(Integer) ; grp(Integer, Integer) ; any.
MenuField ::= field(Integer, String, MenuFieldType).
MenuFieldType ::= person ; key ; agent ; text ; number.
MenuWord ::= say(String) ; at(Integer).
''';
      const program = '''
Peer ::= Key.
Ask ::= ask(Peer?).
YesNo ::= yes ; no.
Ask =::= social_menu([button("Ask", [act(ask, 1, [1], [], [], [], [], [])])]).
YesNo? =::= approval_sentence.
procedure (Ask)*request(Integer?).
(ask(_))*request(_).
procedure (YesNo?)*approve(Integer?).
(yes)*approve(_).
''';
      final c = compile(types + program);
      final drawn = RegExp(r'^Drawn ::= (.*)\.$', multiLine: true)
          .firstMatch(c.source)!
          .group(1)!;
      expect(drawn, contains('social_menu(List(MenuEntry))'));
      expect(drawn, contains('approval_sentence'));
      expect(c.source, contains('named(social_menu([button('));
      expect(c.source, contains('named(approval_sentence, '));
      expect(
          () => compile(program),
          throwsA(predicate((e) => e.toString().contains(
              'The widget term social_menu/1 a widget declaration names has '
              'no type declaration in scope'))));
    });

    test('an act that does not read as the grammar has it is no declaration',
        () {
      // A field's kind is a constant: one of the kinds by its variable, or
      // the type a text's variable carries (vGLP 37fe038, Section 5.4), so
      // a kind that is no constant does not read; until vGLP 37fe038 a
      // constant outside the kinds, other, was the case here.
      expect(
          DeclaredWidget.tryParse('social_menu([button("X", '
              '[act(x, 1, [1], [], [], [field(2, "s", f(x))], [], [])])])'),
          isNull);
      expect(
          DeclaredWidget.tryParse(
              'social_menu([act(x, "Tab", 1, [], [], [])])'),
          isNull);
    });

    test('a text field of a typed variable reads with its type as its kind, '
        'as email (vGLP 37fe038, Section 5.4)', () {
      final w = DeclaredWidget.tryParse('social_menu([button("Register", '
          '[act(register, 1, [1], [], [], [field(2, "email", email)], [], [])])])');
      expect(w, isNotNull);
      final f = w!.buttons.single.acts.single.fields.single;
      expect(f.type, 'email');
      expect(f.isText, isTrue);
    });

    test('are refused where W is not an atom, T not a moded type, or two name '
        'one moded type', () {
      expect(() => compile('''
YesNo ::= yes ; no.
YesNo? =::= toggle(big).
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
'''), refused('is not an atom naming a widget'));
      expect(() => compile('''
YesNo ::= yes ; no.
yes =::= toggle.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
'''), refused('is not a moded type'));
      expect(() => compile('''
YesNo ::= yes ; no.
YesNo? =::= toggle.
YesNo? =::= lamp.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
'''), refused('Two widget declarations'));
    });

    test('keep the lines of the source, so an error after one is reported '
        'where it is', () {
      expect(() => compile('''
YesNo ::= yes ; no.
YesNo? =::= toggle.
procedure (YesNo?)*ask(Integer?).
(yes)*ask(_).
ask(1, t).
'''), throwsA(isA<CompileError>().having((e) => e.line, 'line', 5)));
    });
  });
  // "A vGLP program declares the type of its output to its person by
  // defining the type Output, a reserved name; the dispatcher draws that
  // output as a thread whose elements are drawn by the widget of Output"
  // (vGLP 169b008, Definition "Canonical Compilation"); a program whose
  // output end is anonymous defines none and draws nothing, the output thread
  // is construct 0 and the questions are numbered from 1, and an Output with
  // a position the person writes is refused, naming it (vGLP, 2026-10-13
  // 19:25 UTC, items 1, 3 and 4).
  group('the output to the person, of the reserved type Output', () {
    test('defined: dispatch/3 typed Stream(Output), the dispatcher given the '
        'thread of Output\'s widget, each tuple a form headed by its functor',
        () {
      final c = compile('''$card
Output ::= said(Peer) ; heard(Peer, Integer) ; ok.
''');
      expect(c.widgets['Output'],
          "thread(menu([form(said, [field('Peer', shown)]), "
          "form(heard, [field('Peer', shown), field('Integer', shown)]), "
          "shown]))");
      expect(
          c.source,
          contains("dispatch(Stream(Ask(Question))?, "
              "PersonChannel(Drawn)?, "
              "Channel(Stream(Input(Drawn)), Stream(Output)))."));
      // The compiled program draws its output as construct 0, its value
      // under output, and hands the draws to the generic dispatcher, which
      // numbers the questions from 1 (vGLP, Definition "Construct Process").
      expect(
          c.source,
          contains("dispatch(Asks, PCh, ch(MIn?, MOut)) :- dispatch(Asks?, "
              "PCh?, MIn, ODs?, G0s, Ss), output(thread(menu(["));
      // Construct 0 takes its grants, route 0, and draws again on refresh
      // what it last drew (vGLP d433f71, Section 6.3).
      expect(c.source, contains('MOut?, G0s?, ODs), constructs(Ss?).'));
      expect(c.source, contains('[route(0, G0s)], [], 1, Ss)'));
      expect(c.source,
          contains('output_more(W, Ms, Es, [refresh | Gs], Ds?) :- '
              'output_draw(W?, Ms?, Es?, Gs?, Ds).'));
      expect(c.source, contains('[draw(0, W?, output([])) | Ds?]'));
      expect(c.source, contains('[draw(0, W?, output(Es?)) | Ds?]'));
      expect(c.source, contains('merge_draws(ODs?, DOut?, POut)'));
      expect(c.source, contains('[], [], 1, Ss)'));
      expect(c.source, contains('Drawn ::= card_w(View_card) ; output(List(Output)) ; '
          'YesNo.'));
    });

    test('undefined: dispatch/3 calls the dispatcher that draws nothing of the '
        'output', () {
      final c = compile(card);
      expect(c.widgets.containsKey('Output'), isFalse);
      expect(
          c.source,
          contains("PersonChannel(Drawn)?, "
              "Channel(Stream(Input(Drawn)), Stream(Draw(Drawn))))."));
      expect(c.source,
          contains('dispatch(Asks, PCh, MCh?) :- dispatch(Asks?, PCh?, MCh, Ss)'));
    });

    test('a primitive Output: a thread of shown elements', () {
      final c = compile('''$card
Output ::= String.
''');
      expect(c.widgets['Output'], 'thread');
    });

    // "A value the program writes to its person outside a question is drawn
    // likewise, by the widget of its declared type" (Definition "Default
    // Widget"); "the compiled program draws that output, construct 0, by the
    // widget of its type Stream(Output), by default a thread whose elements
    // are drawn by the widget of Output" (vGLP 99c7dc8, canonical-
    // compilation.tex); a declared one drawn as named(W, D) (vGLP 92e6d3b).
    test('a declared Output: each element drawn by named(W, D), D the default '
        'widget of Output', () {
      final c = compile('''$card
Output ::= said(Peer) ; ok.
Output =::= said_line.
''');
      const d = "menu([form(said, [field('Peer', shown)]), shown])";
      expect(c.widgets['Output'], 'thread(named(said_line, $d))');
      expect(c.source,
          contains('output(thread(named(said_line, $d)), MOut?, G0s?, ODs)'));
    });

    test('a declared Stream(Output): construct 0 drawn by named(W, D), D the '
        'thread of the elements', () {
      final c = compile('''$card
Output ::= said(Peer) ; ok.
Stream(Output) =::= last_state.
''');
      const d = "thread(menu([form(said, [field('Peer', shown)]), shown]))";
      expect(c.widgets['Output'], 'named(last_state, $d)');
      expect(c.source,
          contains('output(named(last_state, $d), MOut?, G0s?, ODs)'));
    });

    test('an Output with a position the person writes is refused, naming it',
        () {
      expect(
          () => compile('''$card
Output ::= ask(Peer, YesNo?).
'''),
          refused('The type Output, the type of the program\'s output to its '
              'person, has a position the person writes'));
    });
  });
}

