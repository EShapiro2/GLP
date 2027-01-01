package org.chromium.support_lib_boundary;

/** The part used here of the interface that Android's WebView offers to AndroidX WebKit, by the same names. */
public interface WebViewProviderBoundaryInterface {
  void addWebMessageListener(String name, String[] rules, java.lang.reflect.InvocationHandler listener);
  java.lang.reflect.InvocationHandler addDocumentStartJavaScript(String script, String[] rules);
}
