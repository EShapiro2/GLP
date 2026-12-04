import 'dart:io' show InternetAddress, InternetAddressType;

import 'ip_address.dart';

/// The boundary between the layer's [IpAddress] and `dart:io`'s
/// `InternetAddress`, which the UDP sockets, the hole-punch service and the
/// host's interfaces speak, and which only the VM implements.  Each way
/// keeps the text where `dart:io` accepts it, so an address crosses with its
/// zone and its spelling as before [IpAddress] stood in the layer.
extension InternetAddressToIp on InternetAddress {
  IpAddress toIpAddress() => IpAddress.withText(rawAddress, address);
}

extension IpToInternetAddress on IpAddress {
  /// The `InternetAddress` of this address: parsed from its text, so that a
  /// zone the host knows is kept, or else made from its bytes
  /// (`InternetAddress.fromRawAddress`, plan 4 Task 2's Interfaces).  The VM
  /// refuses a zone naming no interface of this host (`fe80::1%awdl0` after
  /// the interface went), which [IpAddress.tryParse] cannot know of, and the
  /// conversion must not throw where the sockets are reached: the VM's
  /// `sendTo` and `InternetAddress`'s `==` take the bytes and not the zone.
  InternetAddress toInternetAddress() =>
      InternetAddress.tryParse(address) ??
      InternetAddress.fromRawAddress(rawAddress);
}

extension IpAddressTypeToIo on IpAddressType {
  InternetAddressType toInternetAddressType() => this == IpAddressType.ipv6
      ? InternetAddressType.IPv6
      : InternetAddressType.IPv4;
}
