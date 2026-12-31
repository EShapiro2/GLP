package app.grassroots.isohost;

import android.app.*;
import android.content.*;
import android.os.*;
import android.os.Process;
import android.security.keystore.*;
import android.util.Log;
import android.view.*;
import android.widget.*;
import java.io.*;
import java.net.*;
import java.security.*;
import java.util.*;

/** The host: holds a secret in memory, one in a file and a key, and shows the view that a service's process draws. */
public class Host extends Activity {
  static final String TAG = "ISOHOST", ALIAS = "isohost-secret";
  static final byte[] MARK = "ISOHOST-CANARY:".getBytes();
  static byte[] canary; // MARK, then 32 random bytes; never written anywhere
  String fileSecret; File file; TextView text; SurfaceView surface; Messenger service; ServiceConnection connection;

  static String hex(byte[] b, int from, int n) { StringBuilder s = new StringBuilder(); for (int i = from; i < from + n; i++) s.append(String.format("%02x", b[i])); return s.toString(); }
  void log(String s) { Log.i(TAG, "host: " + s); runOnUiThread(() -> text.append(s + "\n")); }

  @Override public void onCreate(Bundle saved) {
    super.onCreate(saved);
    LinearLayout all = new LinearLayout(this); all.setOrientation(LinearLayout.VERTICAL); all.setPadding(20, 120, 20, 60);
    text = new TextView(this); text.setTextSize(9);
    LinearLayout row = new LinearLayout(this);
    for (String m : new String[]{"iso", "web"}) { Button b = new Button(this); b.setText("start " + m); b.setOnClickListener(v -> go(m)); row.addView(b); }
    ScrollView scroll = new ScrollView(this); scroll.addView(text);
    surface = new SurfaceView(this); surface.setZOrderOnTop(true);
    all.addView(row); all.addView(scroll, new LinearLayout.LayoutParams(-1, 0, 1)); all.addView(surface, new LinearLayout.LayoutParams(-1, 0, 1));
    setContentView(all);
    try {
      byte[] r = new byte[32]; new SecureRandom().nextBytes(r);
      canary = Arrays.copyOf(MARK, MARK.length + 32); System.arraycopy(r, 0, canary, MARK.length, 32);
      new SecureRandom().nextBytes(r); fileSecret = hex(r, 0, 32);
      file = new File(getFilesDir(), "secret.txt"); try (FileOutputStream o = new FileOutputStream(file)) { o.write(fileSecret.getBytes()); }
      KeyGenerator0.make(ALIAS);
      log("pid " + Process.myPid() + " uid " + Process.myUid() + " sdk " + Build.VERSION.SDK_INT + " " + Build.MODEL + " " + Build.FINGERPRINT);
      log("secrets: memory " + hex(canary, MARK.length, 32) + " file " + fileSecret + " key " + ALIAS);
    } catch (Exception e) { log("setup failed: " + e); }
    String m = getIntent().getStringExtra("mode"); if (m != null) surface.postDelayed(() -> go(m), 1500);
  }
  @Override protected void onNewIntent(Intent i) { super.onNewIntent(i); String m = i.getStringExtra("mode"); if (m != null) go(m); }

  void go(String mode) {
    if (connection != null) { unbindService(connection); connection = null; }
    log("--- " + mode);
    connection = new ServiceConnection() {
      public void onServiceConnected(ComponentName n, IBinder b) {
        service = new Messenger(b);
        try { b.linkToDeath(() -> { log(mode + ": THE PROCESS ENDED"); runOnUiThread(() -> { if (connection != null) { unbindService(connection); connection = null; } }); }, 0); } catch (RemoteException e) { log("dead already: " + e); }
        Bundle d = new Bundle();
        d.putInt("pid", Process.myPid()); d.putString("file", file.getPath()); d.putString("dir", getDataDir().getPath()); d.putString("alias", ALIAS);
        d.putBinder("token", surface.getHostToken()); d.putInt("w", surface.getWidth()); d.putInt("h", surface.getHeight());
        send(1, d);
      }
      public void onServiceDisconnected(ComponentName n) { log(mode + ": service disconnected"); }
    };
    log("bindService " + bindService(new Intent(this, mode.equals("iso") ? IsoService.class : WebService.class), connection, BIND_AUTO_CREATE));
  }
  void send(int what, Bundle d) { try { Message m = Message.obtain(null, what); m.setData(d); m.replyTo = back; service.send(m); } catch (RemoteException e) { log("send " + e); } }

  final Messenger back = new Messenger(new Handler(Looper.getMainLooper()) {
    @Override public void handleMessage(Message m) {
      Bundle d = m.getData(); d.setClassLoader(SurfaceControlViewHost.SurfacePackage.class.getClassLoader());
      switch (m.what) {
        case 1: log("from the service, sending uid " + m.sendingUid + ": " + d.getString("text")); break;
        case 2: surface.setChildSurfacePackage(d.getParcelable("surface", SurfaceControlViewHost.SurfacePackage.class)); log("A2 the service's surface is shown"); break;
        case 3: log("A8 tap received: " + d.getString("text"));
          new AlertDialog.Builder(Host.this).setTitle("IsoHost asks").setMessage("Do you consent?").setPositiveButton("Yes", (a, b) -> log("A8 consent given in the host")).show(); break;
        case 4: { boolean ok = false; ArrayList<String> got = d.getStringArrayList("found"); String mine = hex(canary, MARK.length, 32); for (String g : got) ok |= g.equals(mine);
          log("A6 candidates " + got.size() + ", the host's memory secret is " + (ok ? "AMONG THEM: READ" : "not among them")); break; }
        case 5: log("A5 the file's secret was " + (fileSecret.equals(d.getString("text")) ? "READ" : "not read")); break;
        case 6: new Thread(() -> { // A3: the page fetched by the host, handed over as a string
          try { HttpURLConnection c = (HttpURLConnection) new URL("https://example.com/").openConnection(); Scanner s = new Scanner(c.getInputStream()).useDelimiter("\\A"); String h = s.next();
            log("A3 the host fetched example.com: " + c.getResponseCode() + ", " + h.length() + " characters"); Bundle b = new Bundle(); b.putString("html", h); send(2, b);
          } catch (Exception e) { log("A3 host fetch failed: " + e); } }).start(); break;
      }
    }
  });
}

class KeyGenerator0 {
  static void make(String alias) throws Exception {
    javax.crypto.KeyGenerator g = javax.crypto.KeyGenerator.getInstance("AES", "AndroidKeyStore");
    g.init(new KeyGenParameterSpec.Builder(alias, KeyProperties.PURPOSE_ENCRYPT | KeyProperties.PURPOSE_DECRYPT).setBlockModes("GCM").setEncryptionPaddings("NoPadding").build()); g.generateKey();
  }
}
