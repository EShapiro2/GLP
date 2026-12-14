/// The GLP side of a logic package: the file of typed GLP procedures that a
/// contract's owner keeps beside the contract, `NAME-functions.glp`, through
/// which the platform the compiler prints calls a contract's functions (vGLP,
/// Section 5.4, "any other relation or function of a value type, which the
/// owner of the type gives as a typed GLP procedure").  For a logic package
/// the file is printed from its manifest: each function is a procedure whose
/// last argument is its value and whose body calls the package by
/// `package_call/4`, naming it `name@hash`: the pin of the package map,
/// printed into the program's own text.  The contract's functions thus come from the package
/// through the door the compiler already has.
library;

import 'manifest.dart';

/// The GLP type of a place of type [t]: a number for `Integer` and `Real`,
/// a constant (the text of the value) for `String` and a declared type.
String glpType(ValueType t) => switch (t.name) {
      'Integer' => 'Integer',
      'Real' => 'Number',
      _ => 'Constant',
    };

String _guard(ValueType t, String v) => switch (t.name) {
      'Integer' => 'integer($v?)',
      'Real' => 'number($v?)',
      _ => 'string($v?)',
    };

/// The value where an argument is not of its type, as Chess-functions.glp
/// gives one: 0 for a number, the empty text for a constant.
String _none(ValueType t) => switch (t.name) {
      'Integer' || 'Real' => '0',
      _ => "''",
    };

/// The file `NAME-functions.glp` for the logic package [m] of hash [hash].
String glpFunctionsFile(Manifest m, String hash) {
  if (m.kind != PackageKind.logic) {
    throw ManifestError('${m.name} is not a logic package');
  }
  final b = StringBuffer()
    ..writeln('%% The functions of the logic package ${m.name} ${m.version}, hash $hash,')
    ..writeln('%% as packages/bin/gpm.dart prints them from its manifest: each procedure calls')
    ..writeln('%% the package by package_call/4 (root programs/self.glp), named by its name and')
    ..writeln('%% hash, so the program\'s own text pins the code it runs; its value is its last')
    ..writeln('%% argument; an argument not of its type gives the value of none.  Do not edit:')
    ..writeln('%% print it again.');
  for (final f in m.functions) {
    if (f.results.length != 1) {
      throw ManifestError('${m.name}.${f.name}: a contract function has one value');
    }
    final r = f.results.single;
    final types = [...f.params.map(glpType), glpType(r)];
    final args = [for (var i = 0; i < f.params.length; i++) 'A${i + 1}'];
    final call = "package_call('${m.name}@$hash', '${f.name}', [${args.map((a) => '$a?').join(', ')}], V)";
    b
      ..writeln()
      ..writeln('exported procedure ${f.name}(${[
        ...f.params.map((t) => '${glpType(t)}?'),
        types.last
      ].join(', ')}).');
    if (args.isEmpty) {
      b.writeln('${f.name}(V?) :- $call.');
    } else {
      final guards = [for (var i = 0; i < args.length; i++) _guard(f.params[i], args[i])];
      b
        ..writeln('${f.name}(${[...args, 'V?'].join(', ')}) :- ${guards.join(', ')} |')
        ..writeln('    $call.')
        ..writeln('${f.name}(${[...args.map((_) => '_'), _none(r)].join(', ')}) :- otherwise | true.');
    }
  }
  return b.toString();
}
