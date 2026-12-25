/// An internet in memory, of IPv4 and IPv6, for the layer's UDP sockets: what
/// the layer does with an address of each family is tested on a machine that
/// has one family only, and with public addresses.
library;

import 'dart:async';
import 'dart:collection';
import 'dart:io';
import 'dart:typed_data';

/// The hosts of one internet, and the UDP sockets bound on them.
class TestInternet {
  /// The sockets bound, by the `address port` they are reached at.
  final Map<String, _TestSocket> _sockets = {};

  /// Every datagram sent, in order, delivered or not.
  final List<({InternetAddress from, InternetAddress to, Uint8List data})>
      sent = [];

  /// The hosts' sockets closed by a send of a family the host has no address
  /// of, by the address it was sent to.
  final List<InternetAddress> refused = [];

  /// When set, a datagram it returns true of is lost on the way.
  bool Function(InternetAddress from, InternetAddress to, Uint8List data)?
      lose;

  /// A host with the address given of each family, or none of it.  Behind a
  /// [firewall], as a phone is behind its network's, its sockets receive only
  /// from where they have sent.  With [localIpv6] it reads that address as
  /// its own, one of its local network alone, with no route to the internet.
  TestHost host({
    String? ipv4,
    String? ipv6,
    String? localIpv6,
    bool firewall = false,
  }) =>
      TestHost._(
        this,
        firewall,
        {
          if (ipv4 != null) InternetAddressType.IPv4: InternetAddress(ipv4),
          if (ipv6 != null) InternetAddressType.IPv6: InternetAddress(ipv6),
        },
        [if (localIpv6 != null) InternetAddress(localIpv6)],
      );

  static String _key(InternetAddress address, int port) =>
      '${address.address} $port';

  void _deliver(
      InternetAddress from, int fromPort, InternetAddress to, int toPort,
      Uint8List data) {
    sent.add((from: from, to: to, data: data));
    if (lose?.call(from, to, data) ?? false) return;
    Timer.run(() => _sockets[_key(to, toPort)]
        ?._receive(Datagram(data, from, fromPort)));
  }
}

/// A host of a [TestInternet]: [bind] is what a layer on it is given to bind
/// its UDP sockets with, and [addresses] what it reads as its own.
class TestHost {
  TestHost._(
      this._internet, this._firewall, this._addresses, this._unrouted);

  final TestInternet _internet;
  final bool _firewall;
  final Map<InternetAddressType, InternetAddress> _addresses;
  final List<InternetAddress> _unrouted;

  List<InternetAddress> get addresses =>
      [..._addresses.values, ..._unrouted];

  static int _nextPort = 40000;

  /// Binds a socket of the family of [any], the unspecified address of one,
  /// at [port], or at a free one for 0.  A family the host has no address of
  /// is bound too, as the system binds it, and a send from it is refused.
  Future<RawDatagramSocket> bind(InternetAddress any, int port) async {
    final own = _addresses[any.type];
    final socket =
        _TestSocket._(this, own, any, port == 0 ? _nextPort++ : port);
    if (own != null) {
      _internet._sockets[TestInternet._key(own, socket.port)] = socket;
    }
    return socket;
  }
}

class _TestSocket extends Stream<RawSocketEvent> implements RawDatagramSocket {
  _TestSocket._(this._host, this._own, this.address, this.port);

  final TestHost _host;
  TestInternet get _internet => _host._internet;

  /// Where the socket has sent.
  final Set<String> _sentTo = {};

  /// The host's address of the socket's family, or null for none.
  final InternetAddress? _own;

  @override
  final InternetAddress address;

  @override
  final int port;

  final StreamController<RawSocketEvent> _events = StreamController();
  final Queue<Datagram> _inbox = Queue();
  bool _closed = false;

  void _receive(Datagram datagram) {
    if (_closed) return;
    if (_host._firewall &&
        !_sentTo.contains(TestInternet._key(datagram.address, datagram.port))) {
      return;
    }
    _inbox.add(datagram);
    _events.add(RawSocketEvent.read);
  }

  @override
  Datagram? receive() => _inbox.isEmpty ? null : _inbox.removeFirst();

  /// Sends as `dart:io`'s socket does: where the system has no route, the
  /// error goes to the socket's stream and the socket is closed for good.
  @override
  int send(List<int> buffer, InternetAddress address, int port) {
    if (_closed) return 0;
    final own = _own;
    if (own == null) {
      _internet.refused.add(address);
      _events
        ..addError(const SocketException('Send failed: no route'))
        ..add(RawSocketEvent.closed);
      close();
      return 0;
    }
    if (address.type != own.type) {
      throw ArgumentError.value(address, 'address', 'of the other family');
    }
    _sentTo.add(TestInternet._key(address, port));
    _internet._deliver(
        own, this.port, address, port, Uint8List.fromList(buffer));
    return buffer.length;
  }

  @override
  void close() {
    if (_closed) return;
    _closed = true;
    final own = _own;
    if (own != null) _internet._sockets.remove(TestInternet._key(own, port));
    unawaited(_events.close());
  }

  @override
  StreamSubscription<RawSocketEvent> listen(
    void Function(RawSocketEvent event)? onData, {
    Function? onError,
    void Function()? onDone,
    bool? cancelOnError,
  }) =>
      _events.stream.listen(onData,
          onError: onError, onDone: onDone, cancelOnError: cancelOnError);

  @override
  dynamic noSuchMethod(Invocation invocation) => super.noSuchMethod(invocation);
}
