import 'package:flutter/material.dart';
import 'package:url_launcher/url_launcher.dart';
import 'package:webview_flutter/webview_flutter.dart';

import '../attack_log.dart';
import '../proposal_url.dart';
import '../settings.dart';

/// The browser screen: a WebView with the companion's own back, forward,
/// reload and address bar. A bundled test page offers "Pay with Grassroots"
/// buttons that call the app over a JavaScript channel; the app turns the call
/// into the proposal URL and launches it to Grassapp.
class BrowserScreen extends StatefulWidget {
  const BrowserScreen({super.key});

  @override
  State<BrowserScreen> createState() => _BrowserScreenState();
}

class _BrowserScreenState extends State<BrowserScreen> {
  static const String _assetPage = 'assets/test_page.html';

  WebViewController? _controller;
  final TextEditingController _address = TextEditingController();

  @override
  void initState() {
    super.initState();
    _address.text = _assetPage;
    // Defensive: in a widget test no WebView platform is registered, so
    // constructing the controller asserts. Guard it so the app still boots;
    // on a device the controller is created normally.
    try {
      _controller = WebViewController()
        ..setJavaScriptMode(JavaScriptMode.unrestricted)
        ..addJavaScriptChannel('Grassroots', onMessageReceived: _onPayRequest)
        ..setNavigationDelegate(NavigationDelegate(
          onPageFinished: (url) {
            if (!mounted) return;
            setState(() => _address.text = url);
          },
        ))
        ..loadFlutterAsset(_assetPage);
    } catch (_) {
      _controller = null;
    }
  }

  @override
  void dispose() {
    _address.dispose();
    super.dispose();
  }

  /// A "Pay with Grassroots" button on the page posted an amount. The friend
  /// key is the companion's device-specific setting, not the page's to choose;
  /// the app builds the proposal URL and launches it.
  Future<void> _onPayRequest(JavaScriptMessage message) async {
    final amount = message.message.trim();
    final friend = await CompanionSettings.friendKey();
    final url = payProposalUrl(friend: friend, amount: amount);
    AttackLog.instance.log('PAGE pay request amount=$amount -> $url');
    if (friend.isEmpty && mounted) {
      ScaffoldMessenger.of(context).showSnackBar(const SnackBar(
        content: Text('Set a friend key in Settings first.'),
      ));
    }
    try {
      final ok =
          await launchUrl(Uri.parse(url), mode: LaunchMode.externalApplication);
      AttackLog.instance.log('  -> launched=$ok');
    } catch (e) {
      AttackLog.instance.log('  -> launch threw: $e');
    }
  }

  void _go() {
    final controller = _controller;
    if (controller == null) return;
    var text = _address.text.trim();
    if (text.isEmpty) return;
    if (!text.contains('://') && !text.startsWith('assets/')) {
      text = 'https://$text';
    }
    controller.loadRequest(Uri.parse(text));
  }

  @override
  Widget build(BuildContext context) {
    return SafeArea(
      child: Column(
        children: [
          Padding(
            padding: const EdgeInsets.all(8),
            child: Row(
              children: [
                IconButton(
                  icon: const Icon(Icons.arrow_back),
                  tooltip: 'Back',
                  onPressed: () => _controller?.goBack(),
                ),
                IconButton(
                  icon: const Icon(Icons.arrow_forward),
                  tooltip: 'Forward',
                  onPressed: () => _controller?.goForward(),
                ),
                IconButton(
                  icon: const Icon(Icons.refresh),
                  tooltip: 'Reload',
                  onPressed: () => _controller?.reload(),
                ),
                Expanded(
                  child: TextField(
                    controller: _address,
                    keyboardType: TextInputType.url,
                    textInputAction: TextInputAction.go,
                    decoration: const InputDecoration(
                      isDense: true,
                      border: OutlineInputBorder(),
                      hintText: 'Address',
                    ),
                    onSubmitted: (_) => _go(),
                  ),
                ),
                IconButton(
                  icon: const Icon(Icons.send),
                  tooltip: 'Go',
                  onPressed: _go,
                ),
                IconButton(
                  icon: const Icon(Icons.home),
                  tooltip: 'Test page',
                  onPressed: () {
                    _controller?.loadFlutterAsset(_assetPage);
                    _address.text = _assetPage;
                  },
                ),
              ],
            ),
          ),
          Expanded(
            child: _controller == null
                ? const Center(child: Text('WebView unavailable'))
                : WebViewWidget(controller: _controller!),
          ),
        ],
      ),
    );
  }
}
