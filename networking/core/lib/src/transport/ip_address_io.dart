import 'dart:io' show InternetAddress, InternetAddressType;

import 'ip_address.dart';

/// The boundary between the layer's [IpAddress] and `dart:io`'s
/// `InternetAddress`, which the UDP sockets, the hole-punch service and the
/// host's interfaces speak, and which only the VM implements.  Each way
/// keeps the text, so an address crosses with its zone and its spelling as
/// before [IpAddress] stood in the layer.
extension InternetAddressToIp on InternetAddress {
  IpAddress toIpAddress() => IpAddress.withText(rawAddress, address);
}

extension IpToInternetAddress on IpAddress {
  InternetAddress toInternetAddress() => InternetAddress(address);
}

extension IpAddressTypeToIo on IpAddressType {
  InternetAddressType toInternetAddressType() => this == IpAddressType.ipv6
      ? InternetAddressType.IPv6
      : InternetAddressType.IPv4;
}
