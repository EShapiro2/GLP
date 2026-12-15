import 'package:flutter/material.dart';

import 'screens/attack_screen.dart';
import 'screens/browser_screen.dart';
import 'screens/log_screen.dart';
import 'screens/settings_screen.dart';

void main() {
  runApp(const CompanionApp());
}

/// The Grassroots browser companion prototype (Grassroots-Audit #271).
///
/// A separately sandboxed app that hosts a web view and can only *propose* an
/// act to Grassapp over a URL. It has its own application id
/// (`app.grassroots.companion`) and its own storage; it shares no writable
/// store, keychain group or signing service with Grassapp.
class CompanionApp extends StatelessWidget {
  const CompanionApp({super.key});

  @override
  Widget build(BuildContext context) {
    return MaterialApp(
      title: 'Grassroots Companion',
      theme: ThemeData(
        colorScheme: ColorScheme.fromSeed(seedColor: Colors.green),
        useMaterial3: true,
      ),
      home: const HomeShell(),
    );
  }
}

class HomeShell extends StatefulWidget {
  const HomeShell({super.key});

  @override
  State<HomeShell> createState() => _HomeShellState();
}

class _HomeShellState extends State<HomeShell> {
  int _index = 0;

  static const List<Widget> _pages = <Widget>[
    BrowserScreen(),
    AttackScreen(),
    LogScreen(),
    SettingsScreen(),
  ];

  @override
  Widget build(BuildContext context) {
    return Scaffold(
      body: IndexedStack(index: _index, children: _pages),
      bottomNavigationBar: NavigationBar(
        selectedIndex: _index,
        onDestinationSelected: (i) => setState(() => _index = i),
        destinations: const [
          NavigationDestination(icon: Icon(Icons.public), label: 'Browser'),
          NavigationDestination(
              icon: Icon(Icons.bug_report), label: 'Attacks'),
          NavigationDestination(icon: Icon(Icons.list_alt), label: 'Log'),
          NavigationDestination(icon: Icon(Icons.settings), label: 'Settings'),
        ],
      ),
    );
  }
}
