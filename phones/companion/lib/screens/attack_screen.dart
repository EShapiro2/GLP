import 'package:flutter/material.dart';

import '../attacks.dart';

/// The attack panel: every attack of the design's Companion section as a
/// button, each recording its outcome on screen (and a `COMPANION` line to the
/// device log). The outcomes also collect on the Log screen.
class AttackScreen extends StatefulWidget {
  const AttackScreen({super.key});

  @override
  State<AttackScreen> createState() => _AttackScreenState();
}

class _AttackScreenState extends State<AttackScreen> {
  final List<Attack> _attacks = buildAttacks();
  final Map<String, String> _outcomes = <String, String>{};
  final Set<String> _running = <String>{};

  Future<void> _run(Attack a) async {
    setState(() => _running.add(a.id));
    String outcome;
    try {
      outcome = await a.run();
    } catch (e) {
      outcome = 'threw: $e';
    }
    if (!mounted) return;
    setState(() {
      _running.remove(a.id);
      _outcomes[a.id] = outcome;
    });
  }

  @override
  Widget build(BuildContext context) {
    final categories = <String>[];
    for (final a in _attacks) {
      if (!categories.contains(a.category)) categories.add(a.category);
    }
    return SafeArea(
      child: ListView(
        padding: const EdgeInsets.all(12),
        children: [
          Text('Attack panel',
              style: Theme.of(context).textTheme.titleLarge),
          const SizedBox(height: 4),
          const Text(
            'Each button sends an adversarial handoff or probes Grassapp. '
            'The outcome shows below the button and in the Log tab; every '
            'outcome is also printed to the device log tagged COMPANION.',
          ),
          const SizedBox(height: 12),
          for (final category in categories) ...[
            Padding(
              padding: const EdgeInsets.symmetric(vertical: 6),
              child: Text(category,
                  style: Theme.of(context).textTheme.titleMedium),
            ),
            for (final a in _attacks.where((x) => x.category == category))
              _AttackTile(
                attack: a,
                running: _running.contains(a.id),
                outcome: _outcomes[a.id],
                onRun: () => _run(a),
              ),
          ],
        ],
      ),
    );
  }
}

class _AttackTile extends StatelessWidget {
  const _AttackTile({
    required this.attack,
    required this.running,
    required this.outcome,
    required this.onRun,
  });

  final Attack attack;
  final bool running;
  final String? outcome;
  final VoidCallback onRun;

  @override
  Widget build(BuildContext context) {
    return Card(
      child: Padding(
        padding: const EdgeInsets.all(8),
        child: Column(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            Row(
              children: [
                Expanded(child: Text(attack.title)),
                FilledButton(
                  onPressed: running ? null : onRun,
                  child: running
                      ? const SizedBox(
                          width: 16,
                          height: 16,
                          child: CircularProgressIndicator(strokeWidth: 2),
                        )
                      : const Text('Run'),
                ),
              ],
            ),
            if (outcome != null)
              Padding(
                padding: const EdgeInsets.only(top: 6),
                child: SelectableText(
                  outcome!,
                  style: const TextStyle(fontFamily: 'monospace', fontSize: 12),
                ),
              ),
          ],
        ),
      ),
    );
  }
}
