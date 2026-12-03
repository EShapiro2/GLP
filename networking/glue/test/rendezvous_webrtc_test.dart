import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:sodium/sodium_sumo.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_glue/headless_glp_network.dart';

// The core's test support, not library code: webrtc_dart is a dev dependency
// of this package and of the core alone.
import '../../core/test/support/webrtc_dart_engine.dart';

/// A browser and a phone meet through the GLP rendezvous agent and connect
/// over WebRTC (GNA ip.tex, "Card" and "Punch by card"; rendezvous.tex,
/// "Invitation links" and "Reconnection", branch webrtc-browsers).
///
/// Three headless layers in this process, each under a madGLP agent through
/// the adapter: the rendezvous server, its layer marked a rendezvous server
/// and listening for browsers on a WebSocket beside its UDP port, running
/// `programs/examples/rendezvous/rv_agent.glp`; a browser-like agent, whose
/// layer's WAN carrier is the WebSocket to the server and which has no UDP
/// socket; and a phone-like agent over UDP.  Both endpoints are given a
/// WebRTC engine, webrtc_dart's pure-Dart RTCPeerConnection, and declare the
/// server, which answers their STUN.
///
/// The server's `peer_address/2` reports `webrtc` for the browser, whose
/// session is on its WebSocket, so `rv_agent` answers each party with
/// `card(Key, Theirs, Mine)` and not `punch(Key, Address)`; each declares the
/// other a peer and calls `punch_webrtc(Key?, Theirs?, Mine)`, which binds
/// Mine to its card and, once Theirs, the other's, arrives through the
/// server, completes the connection: the two hold a session over a WebRTC
/// data channel and a message passes between them over it.
///
/// Every wait is on the event it tests, with no clock (networking/CLAUDE.md,
/// rule 4).  Needs a native libsodium; self-skips when absent.
void main() {
  SodiumSumo? sodium;
  String? sodiumUnavailable;

  setUpAll(() async {
    try {
      sodium = await initHeadlessSodium();
    } on Object catch (e) {
      sodiumUnavailable = 'libsodium unavailable, skipping: $e';
    }
  });

  bool skipped() {
    if (sodiumUnavailable == null) return false;
    markTestSkipped(sodiumUnavailable!);
    return true;
  }

  // The endpoints' program, for the browser-like and the phone-like agent
  // alike: the smallest stand-in for the social graph's part, as the
  // friends' program of rendezvous_server_test.dart is, whose acts it takes,
  // answered by cards (rv_client.glp, handle_reply/1).
  //
  //   attest(F)               sign the pair of this agent's key and F, the
  //                           smaller first, and report attestation(F, Sig)
  //   present(Rv, F, Sig)     present to the server Rv Sig, F's signature
  //                           over the pair, naming F (Rendezvous:4)
  //   invite(Rv, RvAddr, Serial, Expiry)
  //                           sign invitation(Me, Rv, RvAddr, Serial, Expiry),
  //                           register it with Rv and report link(L)
  //   register_again(Rv, L)   register the link L with Rv once more
  //   redeem_link(Rv, L)      sign redeem(Me, L) and redeem it at Rv
  //   tell(K, Text)           send Text to the agent of key K
  //
  // On any answer card(K, T, M): declare K a peer, a card being made only
  // toward a known peer (GNA ip.tex, "Card"), call punch_webrtc(K, T, M) and
  // report carded(K) to the registration's answer as invitee_carded(K), to
  // the redemption's as inviter_carded(K); on punch(K, Addr), report it,
  // punched(K, Addr) and the like; on rejected, report it; on an answer to a
  // present naming another than the friend named, report other(F).  Each message
  // received from the network is reported, received(M).
  const endpointProgram = r'''
EndpointAct ::= attest(Key)
              ; present(Key, Key, SignedTerm)
              ; invite(Key, String, Integer, Integer)
              ; register_again(Key, SignedTerm)
              ; redeem_link(Key, SignedTerm)
              ; tell(Key, String).
EndpointActs ::= [] ; [EndpointAct | EndpointActs].
SignalReply ::= punch(Key, String) ; card(Key, String, String?) ; rejected.

exported procedure agent(Channel(EndpointActs, Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(N, [])) :- self_key(Me), acts(Me?, In?), net(N?).

procedure acts(Key?, EndpointActs?).
acts(Me, [attest(F) | In]) :- ground(Me?) |
    attest_pair(Me?, F?),
    acts(Me?, In?).
acts(Me, [present(Rv, F, Sig) | In]) :- ground(Me?), ground(F?) |
    send_to_net([msg(Rv?, present(Me?, F?, Sig?, Reply))]),
    on_reply(F?, Reply?),
    acts(Me?, In?).
acts(Me, [invite(Rv, RvAddr, Serial, Expiry) | In]) :- ground(Me?) |
    sign(invitation(Me?, Rv?, RvAddr?, Serial?, Expiry?), Me?, L),
    registered(Me?, Rv?, L?),
    acts(Me?, In?).
acts(Me, [register_again(Rv, L) | In]) :- ground(Me?) |
    send_to_net([msg(Rv?, register(Me?, L?, Reply))]),
    on_registered(Reply?),
    acts(Me?, In?).
acts(Me, [redeem_link(Rv, L) | In]) :- ground(Me?) |
    sign(redeem(Me?, L?), Me?, S),
    send_to_net([msg(Rv?, redeem(Me?, S?, Reply))]),
    on_redeemed(Reply?),
    acts(Me?, In?).
acts(Me, [tell(K, Text) | In]) :- ground(Me?), ground(K?) |
    send_to_net([msg(K?, Text?)]),
    acts(Me?, In?).
acts(_, []).

procedure net(Stream(NetMsg(Constant))?).
net([msg(_, M) | Ms]) :- ground(M?) |
    send_to_user([received(M?)]),
    net(Ms?).
net([]).

procedure registered(Key?, Key?, SignedTerm?).
registered(Me, Rv, L) :- ground(L?) |
    send_to_net([msg(Rv?, register(Me?, L?, Reply))]),
    send_to_user([link(L?)]),
    on_registered(Reply?).

procedure on_registered(SignalReply?).
on_registered(card(K, T, M?)) :- ground(K?) |
    declare(peer(K?)),
    punch_webrtc(K?, T?, M),
    send_to_user([invitee_carded(K?)]).
on_registered(punch(K, Addr)) :- ground(K?), ground(Addr?) |
    send_to_user([invitee_punched(K?, Addr?)]).
on_registered(rejected) :- send_to_user([register_rejected]).

procedure on_redeemed(SignalReply?).
on_redeemed(card(K, T, M?)) :- ground(K?) |
    declare(peer(K?)),
    punch_webrtc(K?, T?, M),
    send_to_user([inviter_carded(K?)]).
on_redeemed(punch(K, Addr)) :- ground(K?), ground(Addr?) |
    send_to_user([inviter_punched(K?, Addr?)]).
on_redeemed(rejected) :- send_to_user([redeem_rejected]).

procedure on_reply(Key?, SignalReply?).
on_reply(F, card(K, T, M?)) :- ground(F?), K? =?= F? |
    declare(peer(K?)),
    punch_webrtc(K?, T?, M),
    send_to_user([carded(K?)]).
on_reply(F, punch(K, Addr)) :- ground(F?), K? =?= F?, ground(Addr?) |
    send_to_user([punched(K?, Addr?)]).
on_reply(F, rejected) :- send_to_user([rejected(F?)]).
on_reply(F, _) :- otherwise | send_to_user([other(F?)]).

procedure attest_pair(Key?, Key?).
attest_pair(K, F) :- ground(K?), ground(F?), K? @< F? |
    sign(attest(K?, F?), K?, Sig),
    report(F?, Sig?).
attest_pair(K, F) :- ground(K?), ground(F?), F? @< K? |
    sign(attest(F?, K?), K?, Sig),
    report(F?, Sig?).

procedure report(Key?, SignedTerm?).
report(F, Sig) :- ground(Sig?) | send_to_user([attestation(F?, Sig?)]).
''';

  late Directory dir;
  late String endpointPath;
  final glpRoot = Directory('../../programs').absolute.path;
  final rootSelfGlpPath = '$glpRoot/self.glp';
  final rvAgentPath = '$glpRoot/examples/rendezvous/rv_agent.glp';

  setUpAll(() {
    // Under the root, programs/ (TGLP modules.tex, "Scope construction"), as
    // rendezvous_server_test.dart writes its friends' program.
    dir = Directory('../../programs/tests')
        .createTempSync('glp_rendezvous_webrtc_');
    endpointPath = File('${dir.path}/endpoint.glp').absolute.path;
    File(endpointPath).writeAsStringSync(endpointProgram);
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  Future<GrassrootsIdentity> identityFromSeed(int fill) async =>
      GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, fill))),
      );

  /// An agent over [layer] running [program], initialized, its layer not
  /// yet started.
  Future<_Agent> agentOver(HeadlessGrassrootsNetwork layer, String id,
      String program, _WatchedEngine? engine) async {
    final key = glp.PubKey.fromList(layer.getIdentity());
    final agent = AgentRuntime(
      agentId: id,
      program: program,
      rootSelfGlpPath: rootSelfGlpPath,
      network: HeadlessGlpNetwork(layer),
    );
    addTearDown(agent.dispose);
    final a = _Agent(key, layer, agent, engine);
    agent.onUserOutput = a.say;
    agent.onOutput = a.transcript.add;
    agent.onPeerConnected = a.connected;
    addTearDown(() => printOnFailure(
        '$id transcript:\n${a.transcript.join('\n')}\n$id said ${a.said}'));
    // Bound to its layer before the layer starts, so that no message the
    // layer delivers finds no agent (bin/rendezvous_server.dart).
    await agent.initialize();
    return a;
  }

  /// The rendezvous server, the browser-like agent and the phone-like agent,
  /// each over its own headless layer, started; each endpoint holding a
  /// session with the server.
  Future<_World> standUp(int rvFill, int browserFill, int phoneFill) async {
    // The server: a rendezvous server's layer, at a static address of its
    // own, listening for browsers on a WebSocket at an ephemeral port, with
    // the rendezvous agent over it, as bin/rendezvous_server.dart runs it.
    final probe = await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final rvPort = probe.port;
    probe.close();
    final rvAddress = '127.0.0.1:$rvPort';
    final rvLayer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(rvFill),
      serverAddress:
          ServerAddress(listenPort: rvPort, publicAddress: rvAddress),
      rendezvousServer: true,
      webSocketPort: 0,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(rvLayer.dispose);
    final rv = await agentOver(rvLayer, 'rendezvous', rvAgentPath, null);
    expect(await rvLayer.start(), isTrue);
    final webSocketPort = rvLayer.webSocketBoundPort!;

    // The browser-like agent: its WAN carrier the WebSocket to the server,
    // no UDP socket; a WebRTC engine.
    final browserEngine = _WatchedEngine();
    final browserLayer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(browserFill),
      wanCarrier: WanCarrier.websocket,
      rendezvousUrl: (_) => Uri.parse('ws://127.0.0.1:$webSocketPort/rv'),
      webRtcEngine: browserEngine,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(browserLayer.dispose);
    browserLayer.wan.putRendezvousServer(rv.key.bytes, rvAddress);
    final browser =
        await agentOver(browserLayer, 'browser', endpointPath, browserEngine);

    // The phone-like agent: over UDP, with a WebRTC engine.
    final phoneEngine = _WatchedEngine();
    final phoneLayer = HeadlessGrassrootsNetwork(
      identity: await identityFromSeed(phoneFill),
      webRtcEngine: phoneEngine,
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(phoneLayer.dispose);
    phoneLayer.wan.putRendezvousServer(rv.key.bytes, rvAddress);
    final phone =
        await agentOver(phoneLayer, 'phone', endpointPath, phoneEngine);

    final browserAtRv = rv.connectedTo(browser.key);
    final phoneAtRv = rv.connectedTo(phone.key);
    expect(await browserLayer.start(), isTrue);
    expect(await phoneLayer.start(), isTrue);
    expect(browserLayer.boundPort, isNull,
        reason: 'the browser-like layer has no UDP socket');
    // Each endpoint holds a session with the server: the browser's on the
    // server's WebSocket, the phone's over UDP.
    await browserAtRv;
    await phoneAtRv;
    return (rv: rv, rvAddress: rvAddress, browser: browser, phone: phone);
  }

  /// That [a] and [b] connect over WebRTC: each layer reports the other
  /// connected over the WAN, the connection each reports being the WebRTC
  /// carrier's path, keyed `wan/` by the carrier once both data channels of
  /// the connection are open (the engine's events: [WebRtcDartEngine]
  /// reports no selected pair, so the carrier keys the path `wan/`).
  Future<void> connectedOverWebRtc(_Agent a, _Agent b) async {
    expect(await a.connectedTo(b.key), glp.Underlay.wan);
    expect(await b.connectedTo(a.key), glp.Underlay.wan);
    await a.engine!.pathOpened;
    await b.engine!.pathOpened;
    expect(a.layer.isPeerReachable(b.key.bytes), isTrue);
    expect(b.layer.isPeerReachable(a.key.bytes), isTrue);
  }

  test(
      'a browser on the WebSocket redeems a phone\'s link: both get cards, '
      'punch_webrtc connects them, and a message passes over the data '
      'channel', () async {
    if (skipped()) return;
    final (:rv, :rvAddress, :browser, :phone) = await standUp(0x8e, 0x8a, 0x8b);

    // The server observes the phone at its UDP address and the browser as a
    // browser's session on its WebSocket.
    expect(rv.layer.wan.observedPeerAddress(phone.key.bytes),
        ObservedAddress.ip('127.0.0.1:${phone.layer.boundPort}'));
    expect(rv.layer.wan.observedPeerAddress(browser.key.bytes),
        ObservedAddress.webrtc);

    // The phone invites by link and registers it with the server; the same
    // registration once more is refused, the serial being registered: the
    // server holds the link before the browser redeems it.
    final expiry = DateTime.now().millisecondsSinceEpoch + 3600 * 1000;
    await phone.agent.injectUserInput(_struct('invite', [
      _const(rv.key.hex),
      _const(rvAddress),
      rt.ConstTerm(1),
      rt.ConstTerm(expiry),
    ]));
    final link = (await phone.saidOne('link')).args[0];
    await phone.agent
        .injectUserInput(_struct('register_again', [_const(rv.key.hex), link]));
    expect(await phone.saidAtom('register_rejected'), isNotNull);

    // The browser redeems it.  peer_address/2 reports webrtc for the
    // browser, so each is answered with cards, not with an address: the
    // browser card(Phone, ...), the phone card(Browser, ...).  Each waits on
    // its first answer of any form, so that an answer by punch or a refusal
    // fails here rather than leaving the wait for the card open.  The phone
    // waits on the answer to its first registration alone, the refusal it
    // reported being the answer to the second.
    await browser.agent
        .injectUserInput(_struct('redeem_link', [_const(rv.key.hex), link]));
    final toBrowser = _expectReply(
        await browser.saidFirstOf(
            {'inviter_carded', 'inviter_punched', 'redeem_rejected'}),
        'inviter_carded');
    final toPhone = _expectReply(
        await phone.saidFirstOf({'invitee_carded', 'invitee_punched'}),
        'invitee_carded');
    expect(_value(toBrowser.args[0]), phone.key.hex);
    expect(_value(toPhone.args[0]), browser.key.hex);

    // punch_webrtc/3 on each side: the two connect over WebRTC.
    await connectedOverWebRtc(browser, phone);

    // The browser sends the phone a message, which reaches the phone's agent.
    // The browser's layer has no UDP socket and its WebSocket goes to the
    // server alone: the message passes over the data channel, whose sends
    // the browser's engine counts.  The count shows only that the channel
    // carried something after the tell: a heartbeat on the same channel
    // counts too.
    final sentBefore = browser.engine!.sent;
    await browser.agent.injectUserInput(_struct(
        'tell', [_const(phone.key.hex), _const('hello from the browser')]));
    final received = await phone.saidOne('received');
    expect(_value(received.args[0]), 'hello from the browser');
    expect(browser.engine!.sent, greaterThan(sentBefore),
        reason: 'the browser sent on a WebRTC data channel after the tell '
            '(the message or a heartbeat on the same channel)');

    for (final p in [browser, phone]) {
      expect(
          p.said.map((t) => t is rt.StructTerm ? t.functor : '$t'),
          isNot(anyOf(contains('redeem_rejected'), contains('inviter_punched'),
              contains('invitee_punched'))),
          reason: '${p.agent.agentId} said ${p.said}');
    }
  }, timeout: Timeout.none);

  test(
      'two friends present to the server, one a browser on the WebSocket: '
      'both get cards and connect over WebRTC', () async {
    if (skipped()) return;
    final (:rv, rvAddress: _, :browser, :phone) =
        await standUp(0x8f, 0x8c, 0x8d);

    // Each signs the pair and the signatures change hands, as on befriending.
    await browser.agent
        .injectUserInput(_struct('attest', [_const(phone.key.hex)]));
    await phone.agent
        .injectUserInput(_struct('attest', [_const(browser.key.hex)]));
    final sigBrowser = (await browser.saidOne('attestation')).args[1];
    final sigPhone = (await phone.saidOne('attestation')).args[1];

    // Each presents the other's signature (Rendezvous:4, Present).
    await browser.agent.injectUserInput(_struct(
        'present', [_const(rv.key.hex), _const(phone.key.hex), sigPhone]));
    await phone.agent.injectUserInput(_struct(
        'present', [_const(rv.key.hex), _const(browser.key.hex), sigBrowser]));

    // Matched, the browser's session being a browser's: each is answered
    // with cards naming the other, not an address.  Each waits on its first
    // answer of any form, so that an answer by punch, a refusal or another
    // key fails here rather than leaving the wait for the card open.
    const replies = {'carded', 'punched', 'rejected', 'other'};
    final toBrowser =
        _expectReply(await browser.saidFirstOf(replies), 'carded');
    final toPhone = _expectReply(await phone.saidFirstOf(replies), 'carded');
    expect(_value(toBrowser.args[0]), phone.key.hex);
    expect(_value(toPhone.args[0]), browser.key.hex);

    await connectedOverWebRtc(browser, phone);

    for (final p in [browser, phone]) {
      expect(
          p.said.map((t) => t is rt.StructTerm ? t.functor : '$t'),
          isNot(anyOf(
              contains('rejected'), contains('punched'), contains('other'))),
          reason: '${p.agent.agentId} said ${p.said}');
    }
  }, timeout: Timeout.none);
}

/// What [standUp] stands up.
typedef _World = ({
  _Agent rv,
  String rvAddress,
  _Agent browser,
  _Agent phone,
});

/// One agent: its key, its layer, its agent, its WebRTC engine, what it said
/// to its person and whom its layer reported connected.
class _Agent {
  _Agent(this.key, this.layer, this.agent, this.engine);
  final glp.PubKey key;
  final HeadlessGrassrootsNetwork layer;
  final AgentRuntime agent;
  final _WatchedEngine? engine;
  final List<rt.Term> said = [];
  final StreamController<rt.Term> _said = StreamController.broadcast();
  final List<String> transcript = [];
  final Map<String, Completer<glp.Underlay>> _connected = {};

  /// What the agent sends its person.
  void say(rt.Term t) {
    said.add(t);
    _said.add(t);
  }

  /// The layer's onPeerConnected, as the runtime passes it on.
  void connected(glp.PubKey pk, glp.Underlay underlay, glp.Application? _) {
    final c = _connected.putIfAbsent(pk.hex, Completer.new);
    if (!c.isCompleted) c.complete(underlay);
  }

  /// The underlay of the first onPeerConnected for [pk], once reported.
  Future<glp.Underlay> connectedTo(glp.PubKey pk) {
    printOnFailure('${agent.agentId} waits for ${pk.hex} connected');
    return _connected.putIfAbsent(pk.hex, Completer.new).future;
  }

  /// The first constant [name] this agent sent its person, once it has sent
  /// it.
  Future<rt.Term> saidAtom(String name) async {
    bool named(rt.Term t) => t is rt.ConstTerm && t.value == name;
    for (final t in said) {
      if (named(t)) return t;
    }
    printOnFailure('${agent.agentId} waits for $name');
    return _said.stream.firstWhere(named);
  }

  /// The first element this agent sent its person that is named in [names],
  /// a constant of that name or a structure of that functor, once it has
  /// sent one.
  Future<rt.Term> saidFirstOf(Set<String> names) async {
    bool named(rt.Term t) =>
        (t is rt.StructTerm && names.contains(t.functor)) ||
        (t is rt.ConstTerm && names.contains(t.value));
    for (final t in said) {
      if (named(t)) return t;
    }
    printOnFailure('${agent.agentId} waits for one of $names');
    return _said.stream.firstWhere(named);
  }

  /// The first element this agent sent its person whose functor is
  /// [functor], once it has sent it.
  Future<rt.StructTerm> saidOne(String functor) async {
    bool named(rt.Term t) => t is rt.StructTerm && t.functor == functor;
    for (final t in said) {
      if (named(t)) return t as rt.StructTerm;
    }
    printOnFailure('${agent.agentId} waits for $functor');
    return await _said.stream.firstWhere(named) as rt.StructTerm;
  }
}

/// [WebRtcDartEngine], watched: [pathOpened] completes when, on a connection
/// it made, this side's data channel is open and the other side's channel
/// has come, the moment the WebRTC carrier opens its path to the peer
/// (WebRtcCarrier._open); [sent] counts the messages sent on its channels.
class _WatchedEngine implements WebRtcEngine {
  final WebRtcEngine _inner = WebRtcDartEngine();
  final Completer<void> _pathOpened = Completer();
  int sent = 0;

  Future<void> get pathOpened => _pathOpened.future;

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async =>
      _WatchedPeer(await _inner.createPeer(stunUrls: stunUrls), this);
}

class _WatchedPeer implements WebRtcPeer {
  _WatchedPeer(this._inner, this._engine);
  final WebRtcPeer _inner;
  final _WatchedEngine _engine;
  bool _ownOpened = false;
  bool _theirsCame = false;

  void _check() {
    if (_ownOpened && _theirsCame && !_engine._pathOpened.isCompleted) {
      _engine._pathOpened.complete();
    }
  }

  @override
  WebRtcChannel openChannel(String label) {
    final channel = _WatchedChannel(_inner.openChannel(label), _engine);
    channel.opened.then((_) {
      _ownOpened = true;
      _check();
    });
    return channel;
  }

  @override
  Stream<WebRtcChannel> get incomingChannels =>
      _inner.incomingChannels.map((channel) {
        _theirsCame = true;
        _check();
        return _WatchedChannel(channel, _engine);
      });

  @override
  Future<String> createOfferAndGather({required Duration limit}) =>
      _inner.createOfferAndGather(limit: limit);

  @override
  Future<void> applyAnswer(String sdp) => _inner.applyAnswer(sdp);

  @override
  Future<WebRtcSelectedPair?> selectedPair() => _inner.selectedPair();

  @override
  Stream<WebRtcPeerState> get states => _inner.states;

  @override
  Future<void> close() => _inner.close();
}

class _WatchedChannel implements WebRtcChannel {
  _WatchedChannel(this._inner, this._engine);
  final WebRtcChannel _inner;
  final _WatchedEngine _engine;

  @override
  Stream<Uint8List> get messages => _inner.messages;

  @override
  Future<void> get opened => _inner.opened;

  @override
  Future<void> get closed => _inner.closed;

  @override
  bool send(Uint8List data) {
    final sent = _inner.send(data);
    if (sent) _engine.sent++;
    return sent;
  }

  @override
  void close() => _inner.close();
}

rt.Term _const(String value) => rt.ConstTerm(value);

/// [reply], an answer the agent reported, which must be the structure of
/// functor [functor].
rt.StructTerm _expectReply(rt.Term reply, String functor) {
  expect(reply is rt.StructTerm ? reply.functor : '$reply', functor,
      reason: 'the first answer reported: $reply');
  return reply as rt.StructTerm;
}

rt.Term _struct(String functor, List<rt.Term> args) =>
    rt.StructTerm(functor, args);

/// The text of a constant the agent sent.
String _value(rt.Term t) => (t as rt.ConstTerm).value.toString();
