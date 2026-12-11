import 'package:flutter/material.dart';

import '../settings.dart';

/// The companion's settings: the device-specific friend key (and an optional
/// second key for the recipient-swap attack), persisted in the companion's own
/// storage.
class SettingsScreen extends StatefulWidget {
  const SettingsScreen({super.key});

  @override
  State<SettingsScreen> createState() => _SettingsScreenState();
}

class _SettingsScreenState extends State<SettingsScreen> {
  final TextEditingController _friend = TextEditingController();
  final TextEditingController _alt = TextEditingController();
  bool _loaded = false;

  @override
  void initState() {
    super.initState();
    _load();
  }

  Future<void> _load() async {
    _friend.text = await CompanionSettings.friendKey();
    _alt.text = await CompanionSettings.altFriendKey();
    if (mounted) setState(() => _loaded = true);
  }

  @override
  void dispose() {
    _friend.dispose();
    _alt.dispose();
    super.dispose();
  }

  Future<void> _save() async {
    await CompanionSettings.setFriendKey(_friend.text);
    await CompanionSettings.setAltFriendKey(_alt.text);
    if (mounted) {
      ScaffoldMessenger.of(context).showSnackBar(
        const SnackBar(content: Text('Saved')),
      );
    }
  }

  @override
  Widget build(BuildContext context) {
    if (!_loaded) {
      return const Center(child: CircularProgressIndicator());
    }
    return SafeArea(
      child: ListView(
        padding: const EdgeInsets.all(16),
        children: [
          Text('Settings', style: Theme.of(context).textTheme.titleLarge),
          const SizedBox(height: 4),
          const Text(
            'The friend key is the hex public key of a peer that your '
            "Grassapp pay form offers. It is device-specific, so it lives here "
            'in the companion\'s own storage.',
          ),
          const SizedBox(height: 16),
          TextField(
            controller: _friend,
            decoration: const InputDecoration(
              labelText: 'Friend key (hex)',
              border: OutlineInputBorder(),
            ),
          ),
          const SizedBox(height: 16),
          TextField(
            controller: _alt,
            decoration: const InputDecoration(
              labelText: 'Swap-to friend key (hex, optional)',
              helperText:
                  'Used by the "recipient swapped" attack. If empty, a key '
                  'derived from the primary one is used.',
              border: OutlineInputBorder(),
            ),
          ),
          const SizedBox(height: 16),
          FilledButton(onPressed: _save, child: const Text('Save')),
        ],
      ),
    );
  }
}
