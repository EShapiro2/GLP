/// An agent that loses its state, and what its peer's program learns of it
/// (IGLP, CGLP 64ab44d, Section "Graceful Exit, Crash and Restart": "At a peer
/// q, the end is retired when q learns the new incarnation of p, from the
/// first message it receives from p after the restart ..., or when q sends on
/// the link and p answers gone ....  The reader or the writer paired with a
/// retired end is widowed ..., so a program waiting on one learns it").
///
/// `p` and `q` have a channel, a stream in each direction, which `p` opened,
/// and each also sends the other cold calls.  `p` ends with no save, and
/// starts again in incarnation 2.  No platform is here, only the runtime.
@Timeout(Duration(minutes: 2))
library;

import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart';

/// Each agent writes on the channel each word of its person's, and cold-calls
/// the other with it where it is call(Word); it tells its person each word it
/// reads, each cold call, and that the channel's reader is widowed.
String _program(String me, String other) => '''
Words   ::= Stream(Constant).
Msg     ::= channel(Channel(Stream(Constant), Stream(Constant))) ; word(Constant) ; hello(Life).
Life    ::= ended.
Act     ::= Constant ; call(Constant) ; hello.
Told    ::= read(Constant) ; called(Constant) ; opened ; reader_widowed ; greeted ; lost.

exported procedure agent(Channel(Stream(Act), Stream(Told))?, Channel(Stream(NetIn(Msg)), Stream(NetMsg(Msg)))?).
agent(ch(In, []), ch(N, Out?)) :- ${me == 'p' ? 'p_starts(In?, N?, Out)' : 'calls(N?, In?, Out)'}.

procedure p_starts(Stream(Act)?, Stream(NetIn(Msg))?, Stream(NetMsg(Msg))).
p_starts([open|In], N, [msg($other, channel(ch(Ys?, Xs)))|Out?]) :- acts(In?, Ys, Out1), reads(Xs?), calls(N?, [], Out2), merge(Out1?, Out2?, Out).
p_starts([call(W)|In], N, [msg($other, word(W?))|Out?]) :- p_starts(In?, N?, Out).
p_starts([hello|In], N, [msg($other, hello(L?))|Out?]) :- keeps(L), p_starts(In?, N?, Out).
p_starts([refresh|In], N, Out?) :- p_starts(In?, N?, Out).
p_starts([], N, Out?) :- calls(N?, [], Out).

procedure calls(Stream(NetIn(Msg))?, Stream(Act)?, Stream(NetMsg(Msg))).
calls([msg(_, word(W))|N], In, Out?) :- ground(W?) | send_to_user([called(W?)]), calls(N?, In?, Out).
calls([msg(_, channel(ch(Xs, Ys?)))|N], In, Out?) :- send_to_user([opened]), reads(Xs?), acts(In?, Ys, Out1), calls(N?, [], Out2), merge(Out1?, Out2?, Out).
calls([msg(_, hello(L))|N], In, Out?) :- send_to_user([greeted]), watches(L?), calls(N?, In?, Out).
calls([pending_link(_, _)|N], In, Out?) :- calls(N?, In?, Out).
calls([], _, []).

%% The agent keeps the writer of the hello that it sent, and gives it no value.
procedure keeps(Life).
keeps(ended) :- wait(1000000000) | true.
%% The agent that read the hello waits on its reader.
procedure watches(Life?).
watches(ended).
watches(L) :- widowed_reader(L?) | send_to_user([lost]).

procedure acts(Stream(Act)?, Stream(Constant), Stream(NetMsg(Msg))).
acts([refresh|In], Ys?, Out?) :- acts(In?, Ys, Out).
acts([call(W)|In], Ys?, [msg($other, word(W?))|Out?]) :- acts(In?, Ys, Out).
acts([W|In], [W?|Ys?], Out?) :- constant(W?), W? =?\\= refresh | acts(In?, Ys, Out).
acts([], [], []).

procedure reads(Stream(Constant)?).
reads([W|Xs]) :- ground(W?) | send_to_user([read(W?)]), reads(Xs?).
reads([]).
reads(Xs) :- widowed_reader(Xs?) | send_to_user([reader_widowed]).
''';

typedef _Held = ({String from, String to, Uint8List payload, String id});

void main() {
  late Directory dir;
  setUpAll(() {
    dir = Directory('../programs/tests').createTempSync('glp_lost_state_');
    File('${dir.path}/p.glp').writeAsStringSync(_program('p', 'q'));
    File('${dir.path}/q.glp').writeAsStringSync(_program('q', 'p'));
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  final layer = <_Held>[];
  final out = <String, List<String>>{};
  var next = 0;
  final agents = <String, AgentRuntime>{};
  final stores = <String, MemoryAgentStateStore>{};
  final keys = {for (final n in ['p', 'q']) n: generateKeyPair()};

  Future<void> start(String name) async {
    final agent = agents[name] = AgentRuntime(
      agentId: name,
      program: '${dir.path}/$name.glp',
      rootSelfGlpPath: File('../programs/self.glp').absolute.path,
      keyPair: keys[name],
      stateStore: stores[name],
    );
    agent.onOutput = (l) {
      if (l.startsWith('< ')) out[name]!.add(l.substring(2));
    };
    agent.onSendMadMessage = (to, payload) async => layer.add((
          from: name,
          to: to,
          payload: Uint8List.fromList(payload),
          id: 'm${next++}',
        ));
    await agent.initialize();
  }

  Future<void> settle() async {
    while (layer.isNotEmpty) {
      final m = layer.removeAt(0);
      await agents[m.to]!
          .onMadMessageReceived(m.from, m.payload, messageId: m.id);
    }
  }

  /// [name]'s person does [act], and every message arrives; what each person
  /// was told by it.
  Future<Map<String, List<String>>> does(String name, Term act) async {
    for (final l in out.values) {
      l.clear();
    }
    await agents[name]!.injectUserInput(act);
    await settle();
    return {
      for (final e in out.entries)
        if (e.value.isNotEmpty) e.key: e.value.toList()
    };
  }

  Term word(String w) => ConstTerm(w);
  Term call(String w) => StructTerm('call', [ConstTerm(w)]);

  setUp(() async {
    layer.clear();
    for (final n in ['p', 'q']) {
      out[n] = [];
      stores[n] = MemoryAgentStateStore();
      await start(n);
    }
    expect(await does('p', word('open')), {
      'q': ['opened']
    });
    expect(await does('p', word('one')), {
      'q': ['read(one)']
    });
    expect(await does('q', word('two')), {
      'p': ['read(two)']
    });
    expect(await does('q', call('three')), {
      'p': ['called(three)']
    });
    // p loses its state: it ends with no save, and starts again.
    agents['p']!.dispose();
    await start('p');
    expect(agents['p']!.ctx!.incarnation, 2);
    await settle();
  });
  tearDown(() {
    for (final a in agents.values) {
      a.dispose();
    }
  });

  test('q writes on the channel: p answers gone, and q\'s reader of the channel '
      'is widowed', () async {
    expect(await does('q', word('lost')), {
      'q': ['reader_widowed']
    });
    // q knows the incarnation of p, so its next cold call arrives; p reads it
    // once it has opened a channel.
    expect(await does('q', call('after')), isEmpty);
    expect(await does('p', word('open')), {
      'p': ['called(after)'],
      'q': ['opened']
    });
    expect(await does('p', word('again')), {
      'q': ['read(again)']
    });
  });

  test('q cold-calls p first: the call is lost, and q\'s reader of the channel '
      'is widowed', () async {
    expect(await does('q', call('lost')), {
      'q': ['reader_widowed']
    });
    expect(await does('p', word('open')), {
      'q': ['opened']
    });
  });

  test('p cold-calls q first: q reads the call, and its reader of the channel '
      'is widowed', () async {
    expect(await does('p', call('new')), {
      'q': unorderedEquals(['called(new)', 'reader_widowed'])
    });
  });

  test('a reader in a cold call is enough: q waits on the reader of p\'s hello, '
      'and learns by p\'s next hello that p lost its state', () async {
    expect(await does('p', word('hello')), {
      'q': unorderedEquals(['greeted', 'reader_widowed'])
    });
    // p goes to the background and comes back: nothing is lost.
    expect(await agents['p']!.save(), isTrue);
    agents['p']!.dispose();
    await start('p');
    expect(agents['p']!.ctx!.incarnation, 2);
    expect(await does('q', call('still')), isEmpty);
    // p loses its state.
    agents['p']!.dispose();
    await start('p');
    expect(agents['p']!.ctx!.incarnation, 3);
    expect(await does('p', word('hello')), {
      'q': unorderedEquals(['greeted', 'lost'])
    });
  });
}
