package app.grassroots.isohost;

import android.content.Intent;
import android.net.VpnService;
import android.os.ParcelFileDescriptor;
import android.util.Log;
import java.io.*;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;

/** p10, R5: a VPN limited to this app, which reads each packet, counts where it was going, and drops it.  The App's own fetcher goes by the Wi-Fi network itself, which a VPN's owner may name. */
public class Shut extends VpnService {
  static volatile boolean up; static final Map<String, Integer> seen = new ConcurrentHashMap<>(); ParcelFileDescriptor tun;
  @Override public int onStartCommand(Intent i, int f, int id) {
    if (tun != null) return START_NOT_STICKY;
    try { tun = new Builder().setSession("IsoHost").addAddress("10.9.9.1", 32).addAddress("fd00:9::1", 128).addRoute("0.0.0.0", 0).addRoute("::", 0).addDnsServer("10.9.9.9").addAllowedApplication(getPackageName()).setBlocking(true).establish(); } catch (Exception e) { Log.i("ISOFETCH", "VPN failed: " + e); return START_NOT_STICKY; }
    up = tun != null; if (up) new Thread(() -> { byte[] b = new byte[32767]; try (FileInputStream in = new FileInputStream(tun.getFileDescriptor())) { for (int n; (n = in.read(b)) >= 0; ) if (n > 0) seen.merge(where(b, n), 1, Integer::sum); } catch (IOException e) { Log.i("ISOFETCH", "VPN ended: " + e); } }).start();
    return START_NOT_STICKY;
  }
  /** The kind and the port only, never an address. */
  static String where(byte[] b, int n) { int v = (b[0] & 0xf0) >> 4, p = v == 4 ? b[9] : b[6], at = v == 4 ? (b[0] & 15) * 4 : 40; String k = p == 17 ? "UDP" : p == 6 ? "TCP" : "protocol " + (p & 255); return "IPv" + v + " " + k + ((p == 17 || p == 6) && n >= at + 4 ? " to port " + ((b[at + 2] & 255) << 8 | b[at + 3] & 255) : ""); }
  @Override public void onDestroy() { up = false; try { if (tun != null) tun.close(); } catch (IOException e) { } super.onDestroy(); }
}
