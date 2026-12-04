<!DOCTYPE html>
<!-- The page every browser test runs in (dart_test.yaml,
     custom_html_template_path): sodium.js, libsodium compiled for the
     browser, loaded before the test, which waits on its `sodium.ready`.
     sodium.js is fetched by tool/fetch_sodium_js.sh, not committed. -->
<html>
  <head>
    <title>{{testName}} Test</title>
    <script src="sodium.js"></script>
    {{testScript}}
    <script src="packages/test/dart.js"></script>
  </head>
</html>
