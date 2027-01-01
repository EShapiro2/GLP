package org.chromium.support_lib_boundary;

/** The part used here of the interface that Android's WebView offers to AndroidX WebKit, by the same names. */
public interface WebViewProviderFactoryBoundaryInterface {
  java.lang.reflect.InvocationHandler createWebView(android.webkit.WebView w);
  String[] getSupportedFeatures();
}
