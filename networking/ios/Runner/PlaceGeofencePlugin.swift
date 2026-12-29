import CoreLocation
import Flutter
import UIKit

/// The iOS half of the place predicates (spec §System Predicates).
///
/// GLP supplies a name and a radius; the layer registers a circular region
/// about the centre the runtime gives --- the one kept from the place's first
/// declaration, at a restart --- or about the device's current location where
/// it gives none, answers with the centre it registered, which the runtime
/// keeps (spec §Geofencing, GNA a1cb804), and reports the crossings the
/// platform observes. The crossing channel carries a registration identifier
/// and `entered`/`exited`, and nothing else; the centre reaches the runtime
/// and no program.
///
/// Crossings are reported in the background too, for which iOS needs the
/// authorization Always (Dan, 2026-12-24). The layer asks for When In Use at
/// the first declaration and for Always once a place stands; iOS shows the
/// second question once. Under Always the system's region monitoring
/// (`startMonitoring(for:)`) reports the crossings, and wakes a suspended
/// application for them; it needs the precise location too. Without it
/// crossings are reported only while the application is active, from location
/// updates evaluated against the same regions, and the layer above is told so.
///
/// Both paths feed one inside/outside state per region, so a crossing is
/// emitted once, on a change, whichever path saw it first. That state is also
/// what makes registration silent: a region centred on the device's current
/// location is entered by construction, and being already inside is not a
/// crossing. A region registered about a given centre is seeded from the
/// current fix where there is one, and from the first fix otherwise, silently
/// either way: a crossing that occurred while the application was not running
/// was unobservable, and is lost (spec §Geofencing).
class PlaceGeofencePlugin: NSObject {
  private let locationManager = CLLocationManager()

  private let crossingChannel: FlutterEventChannel
  private let observabilityChannel: FlutterEventChannel
  private let methodChannel: FlutterMethodChannel

  /// The regions standing, by registration identifier.
  private var regions: [String: CLCircularRegion] = [:]

  /// Whether the device was last seen inside each standing region. A region
  /// centred where the device is is seeded `true` at registration; one
  /// registered about a given centre with no fix at hand has no entry until
  /// the first fix seeds it.
  private var isInside: [String: Bool] = [:]

  /// When each region's inside/outside state was last set or forgotten. A fix
  /// from before then says nothing newer: the first one Core Location delivers
  /// is often a kept one, and would undo a crossing the system reported.
  private var stateSetAt: [String: Date] = [:]

  /// The regions the system failed to monitor, which only the location updates
  /// of an active application watch.
  private var unmonitored: Set<String> = []

  /// What the layer above was last told.
  private var wasObservable = false

  private var crossingSink: FlutterEventSink?
  private var observabilitySink: FlutterEventSink?

  /// Whether the application currently holds the foreground. Without the
  /// authorization Always, crossings are observable only while it does. The
  /// system may start the application in the background, for a crossing.
  private var isActive = UIApplication.shared.applicationState != .background

  /// Registrations waiting on a location fix or on the authorization prompt;
  /// `centre` is the one the runtime gave, nil for the device's location.
  private var pending: [(registrationId: String, radius: CLLocationDistance,
                         centre: CLLocationCoordinate2D?,
                         result: FlutterResult)] = []
  private var awaitingFix = false

  /// iOS monitors at most 20 regions per application.
  private static let regionLimit = 20

  /// The authorization status, read compatibly: the instance property is
  /// iOS 14 and up, and this target still deploys to iOS 13.
  private var authorizationStatus: CLAuthorizationStatus {
    if #available(iOS 14.0, *) {
      return locationManager.authorizationStatus
    }
    return CLLocationManager.authorizationStatus()
  }

  init(messenger: FlutterBinaryMessenger) {
    methodChannel = FlutterMethodChannel(
      name: "grassroots/places", binaryMessenger: messenger)
    crossingChannel = FlutterEventChannel(
      name: "grassroots/places/crossings", binaryMessenger: messenger)
    observabilityChannel = FlutterEventChannel(
      name: "grassroots/places/observability", binaryMessenger: messenger)
    super.init()

    methodChannel.setMethodCallHandler { [weak self] call, result in
      self?.handle(call, result: result)
    }
    crossingChannel.setStreamHandler(
      PlaceStreamHandler(
        onListen: { [weak self] sink in self?.crossingSink = sink },
        onCancel: { [weak self] in self?.crossingSink = nil }))
    observabilityChannel.setStreamHandler(
      PlaceStreamHandler(
        onListen: { [weak self] sink in
          self?.observabilitySink = sink
          // The current state at once: a fresh stream must not be read as
          // "nothing has happened yet" when the truth is that nothing is
          // being watched.
          if let self = self { sink(self.isObservable) }
        },
        onCancel: { [weak self] in self?.observabilitySink = nil }))

    locationManager.delegate = self
    locationManager.desiredAccuracy = kCLLocationAccuracyHundredMeters

    // Monitored regions outlive the process: the system holds them, and a
    // process killed without applicationWillTerminate leaves them standing.
    // A fresh start holds no declarations, so anything still monitored is
    // residue and goes.
    for region in locationManager.monitoredRegions {
      locationManager.stopMonitoring(for: region)
    }
    wasObservable = isObservable

    let center = NotificationCenter.default
    center.addObserver(
      self, selector: #selector(applicationDidBecomeActive),
      name: UIApplication.didBecomeActiveNotification, object: nil)
    center.addObserver(
      self, selector: #selector(applicationWillResignActive),
      name: UIApplication.willResignActiveNotification, object: nil)
  }

  deinit {
    NotificationCenter.default.removeObserver(self)
  }

  // MARK: - Method channel

  private func handle(
    _ call: FlutterMethodCall, result: @escaping FlutterResult
  ) {
    switch call.method {
    case "register":
      guard let args = call.arguments as? [String: Any],
        let registrationId = args["registrationId"] as? String,
        let radius = args["radiusMetres"] as? Double
      else {
        result(FlutterError(
          code: "bad-arguments",
          message: "register needs registrationId and radiusMetres",
          details: nil))
        return
      }
      var centre: CLLocationCoordinate2D? = nil
      if let latitude = args["latitude"] as? Double,
        let longitude = args["longitude"] as? Double
      {
        centre = CLLocationCoordinate2D(latitude: latitude, longitude: longitude)
      }
      register(
        registrationId: registrationId, radius: radius, centre: centre,
        result: result)

    case "unregister":
      guard let args = call.arguments as? [String: Any],
        let registrationId = args["registrationId"] as? String
      else {
        result(FlutterError(
          code: "bad-arguments", message: "unregister needs registrationId",
          details: nil))
        return
      }
      unregister(registrationId)
      result(nil)

    case "dispose":
      releaseEverything()
      result(nil)

    default:
      result(FlutterMethodNotImplemented)
    }
  }

  /// Register a region of `radius` about `centre`, the one the runtime gave,
  /// or about the device's current location where it gave none; answer with
  /// the centre registered, and with nil where the platform refuses.
  private func register(
    registrationId: String, radius: CLLocationDistance,
    centre: CLLocationCoordinate2D?, result: @escaping FlutterResult
  ) {
    guard radius.isFinite, radius > 0 else {
      result(nil)
      return
    }
    guard regions.count < PlaceGeofencePlugin.regionLimit else {
      NSLog("[place] iOS monitors at most %d regions; refusing %@",
            PlaceGeofencePlugin.regionLimit, registrationId)
      result(nil)
      return
    }

    switch authorizationStatus {
    case .notDetermined:
      pending.append((registrationId, radius, centre, result))
      locationManager.requestWhenInUseAuthorization()
      return
    case .restricted, .denied:
      result(nil)
      return
    case .authorizedWhenInUse, .authorizedAlways:
      break
    @unknown default:
      result(nil)
      return
    }

    if let given = centre {
      // The centre is the runtime's; a fix is not needed to register, and the
      // inside/outside state is seeded from the fix at hand, if any.
      finishRegistration(
        registrationId: registrationId, radius: radius, centre: given,
        inside: locationManager.location.map { given.region(radius).contains($0.coordinate) },
        result: result)
      return
    }

    if let fix = locationManager.location {
      finishRegistration(
        registrationId: registrationId, radius: radius,
        centre: fix.coordinate, inside: true, result: result)
      return
    }

    // No fix yet: ask for one and answer when it arrives. A registration is
    // centred on the device's current location, and there is no honest answer
    // without one.
    pending.append((registrationId, radius, nil, result))
    requestFixIfNeeded()
  }

  private func requestFixIfNeeded() {
    guard !awaitingFix, !pending.isEmpty else { return }
    awaitingFix = true
    locationManager.requestLocation()
  }

  /// Register the region and answer with its centre. `inside` seeds whether
  /// the device is in it: true for a region centred where the device is, the
  /// fix's answer for a given centre, and nil where there is no fix yet, the
  /// first fix then seeding it silently.
  private func finishRegistration(
    registrationId: String, radius: CLLocationDistance,
    centre: CLLocationCoordinate2D, inside: Bool?,
    result: @escaping FlutterResult
  ) {
    let capped = min(radius, locationManager.maximumRegionMonitoringDistance)
    let region = CLCircularRegion(
      center: centre, radius: capped, identifier: registrationId)
    region.notifyOnEntry = true
    region.notifyOnExit = true

    regions[registrationId] = region
    // Being already inside at registration is not a crossing.
    setState(registrationId, inside: inside)

    monitor(region)
    locationManager.startUpdatingLocation()
    result(["latitude": centre.latitude, "longitude": centre.longitude])
    askForAlways()
  }

  private func monitor(_ region: CLCircularRegion) {
    if CLLocationManager.isMonitoringAvailable(for: CLCircularRegion.self) {
      unmonitored.remove(region.identifier)
      locationManager.startMonitoring(for: region)
    } else {
      unmonitored.insert(region.identifier)
    }
  }

  /// Ask for the authorization Always, once a place stands and the application
  /// can show the question. iOS shows it once and ignores the request after.
  private func askForAlways() {
    guard isActive, !regions.isEmpty,
      authorizationStatus == .authorizedWhenInUse
    else { return }
    locationManager.requestAlwaysAuthorization()
  }

  private func setState(_ registrationId: String, inside: Bool?) {
    isInside[registrationId] = inside
    stateSetAt[registrationId] = Date()
  }

  private func unregister(_ registrationId: String) {
    guard let region = regions.removeValue(forKey: registrationId) else {
      return
    }
    isInside.removeValue(forKey: registrationId)
    stateSetAt.removeValue(forKey: registrationId)
    unmonitored.remove(registrationId)
    locationManager.stopMonitoring(for: region)
    if regions.isEmpty {
      locationManager.stopUpdatingLocation()
    }
    if isObservable != wasObservable { emitObservability() }
  }

  /// Release every registration. Platforms bound how many regions an
  /// application may monitor, so nothing is left registered once the layer is
  /// done with it.
  func releaseEverything() {
    for region in regions.values {
      locationManager.stopMonitoring(for: region)
    }
    // Anything this process monitors that we have lost track of goes too.
    for region in locationManager.monitoredRegions {
      locationManager.stopMonitoring(for: region)
    }
    regions.removeAll()
    isInside.removeAll()
    stateSetAt.removeAll()
    unmonitored.removeAll()
    for entry in pending { entry.result(nil) }
    pending.removeAll()
    locationManager.stopUpdatingLocation()
  }

  // MARK: - Observability

  /// Whether the platform is reporting crossings at all: while the application
  /// is active under either authorization, and in the background where the
  /// system monitors every standing region.
  private var isObservable: Bool {
    switch authorizationStatus {
    case .authorizedAlways: return isActive || monitorsInBackground
    case .authorizedWhenInUse: return isActive
    default: return false
    }
  }

  /// The system monitors regions under Always with the precise location; with
  /// the approximate one it monitors none.
  private var monitorsInBackground: Bool {
    guard authorizationStatus == .authorizedAlways, unmonitored.isEmpty else {
      return false
    }
    if #available(iOS 14.0, *) {
      return locationManager.accuracyAuthorization == .fullAccuracy
    }
    return true
  }

  private func emitObservability() {
    let observable = isObservable
    if wasObservable && !observable {
      // A crossing from here until the return is lost (spec §Geofencing), so
      // the first fix after it seeds the state instead of reporting one.
      for registrationId in regions.keys {
        setState(registrationId, inside: nil)
      }
    } else if !wasObservable && observable {
      for registrationId in regions.keys {
        stateSetAt[registrationId] = Date()
      }
    }
    wasObservable = observable
    observabilitySink?(observable)
  }

  @objc private func applicationDidBecomeActive() {
    isActive = true
    emitObservability()
    if !regions.isEmpty {
      // Started afresh, the updates begin with a new fix; left running, they
      // bring none to a device that does not move, and its state stays
      // unknown until after its next crossing.
      locationManager.stopUpdatingLocation()
      locationManager.startUpdatingLocation()
    }
    askForAlways()
  }

  @objc private func applicationWillResignActive() {
    isActive = false
    emitObservability()
  }

  // MARK: - Crossings

  /// Report a crossing of [registrationId], if it is a change. Where the
  /// region's state is not yet known --- registered about a given centre with
  /// no fix at hand --- a fix seeds it silently (`seeding`), while the system's
  /// own report of a crossing is one and is reported.
  private func report(registrationId: String, inside: Bool, seeding: Bool = false) {
    guard regions[registrationId] != nil else { return }
    guard isObservable else { return }
    if isInside[registrationId] == nil && seeding {
      setState(registrationId, inside: inside)
      return
    }
    guard isInside[registrationId] != inside else { return }
    setState(registrationId, inside: inside)
    crossingSink?([
      "registrationId": registrationId,
      "crossing": inside ? "entered" : "exited",
    ])
  }
}

// MARK: - CLLocationManagerDelegate

extension PlaceGeofencePlugin: CLLocationManagerDelegate {
  @available(iOS 14.0, *)
  func locationManagerDidChangeAuthorization(_ manager: CLLocationManager) {
    authorizationChanged()
  }

  /// The iOS 13 callback. Both land in the same place.
  func locationManager(
    _ manager: CLLocationManager,
    didChangeAuthorization status: CLAuthorizationStatus
  ) {
    authorizationChanged()
  }

  private func authorizationChanged() {
    if authorizationStatus == .authorizedAlways {
      // What the system refused to monitor before, it monitors now.
      for region in regions.values { monitor(region) }
    }
    emitObservability()

    switch authorizationStatus {
    case .notDetermined:
      return
    case .authorizedWhenInUse, .authorizedAlways:
      requestFixIfNeeded()
    default:
      let waiting = pending
      pending.removeAll()
      for entry in waiting { entry.result(nil) }
    }
  }

  func locationManager(
    _ manager: CLLocationManager, didUpdateLocations locations: [CLLocation]
  ) {
    guard let fix = locations.last else { return }
    awaitingFix = false

    let waiting = pending
    pending.removeAll()
    for entry in waiting {
      if let given = entry.centre {
        finishRegistration(
          registrationId: entry.registrationId, radius: entry.radius,
          centre: given,
          inside: given.region(entry.radius).contains(fix.coordinate),
          result: entry.result)
      } else {
        finishRegistration(
          registrationId: entry.registrationId, radius: entry.radius,
          centre: fix.coordinate, inside: true, result: entry.result)
      }
    }

    // The crossings of an active application: the same geometry the system
    // would apply, applied here to a fix newer than the state it changes.
    for (registrationId, region) in regions {
      if let setAt = stateSetAt[registrationId], fix.timestamp < setAt {
        continue
      }
      report(
        registrationId: registrationId,
        inside: region.contains(fix.coordinate), seeding: true)
    }
  }

  func locationManager(
    _ manager: CLLocationManager, didFailWithError error: Error
  ) {
    NSLog("[place] Location update failed: %@", error.localizedDescription)
    awaitingFix = false
    let waiting = pending
    pending.removeAll()
    for entry in waiting {
      if let given = entry.centre {
        // The runtime's centre needs no fix: the region is registered, its
        // state seeded by the first fix.
        finishRegistration(
          registrationId: entry.registrationId, radius: entry.radius,
          centre: given, inside: nil, result: entry.result)
      } else {
        entry.result(nil)
      }
    }
  }

  func locationManager(
    _ manager: CLLocationManager, didEnterRegion region: CLRegion
  ) {
    report(registrationId: region.identifier, inside: true)
  }

  func locationManager(
    _ manager: CLLocationManager, didExitRegion region: CLRegion
  ) {
    report(registrationId: region.identifier, inside: false)
  }

  func locationManager(
    _ manager: CLLocationManager, monitoringDidFailFor region: CLRegion?,
    withError error: Error
  ) {
    // Expected under When In Use: system region monitoring wants Always. The
    // declaration stands, watched while the application is active.
    NSLog("[place] System region monitoring unavailable for %@: %@",
          region?.identifier ?? "<none>", error.localizedDescription)
    guard let registrationId = region?.identifier,
      regions[registrationId] != nil
    else { return }
    unmonitored.insert(registrationId)
    if isObservable != wasObservable { emitObservability() }
  }
}

// MARK: - Geometry

extension CLLocationCoordinate2D {
  /// The circular region of `radius` about this coordinate, for a containment
  /// test; not the one registered.
  fileprivate func region(_ radius: CLLocationDistance) -> CLCircularRegion {
    CLCircularRegion(center: self, radius: radius, identifier: "")
  }
}

// MARK: - Stream handler

/// One stream handler for both channels; what differs is what it does on
/// listen, which is passed in.
private class PlaceStreamHandler: NSObject, FlutterStreamHandler {
  private let onListenCallback: (@escaping FlutterEventSink) -> Void
  private let onCancelCallback: () -> Void

  init(
    onListen: @escaping (@escaping FlutterEventSink) -> Void,
    onCancel: @escaping () -> Void
  ) {
    onListenCallback = onListen
    onCancelCallback = onCancel
  }

  func onListen(
    withArguments arguments: Any?, eventSink events: @escaping FlutterEventSink
  ) -> FlutterError? {
    onListenCallback(events)
    return nil
  }

  func onCancel(withArguments arguments: Any?) -> FlutterError? {
    onCancelCallback()
    return nil
  }
}
