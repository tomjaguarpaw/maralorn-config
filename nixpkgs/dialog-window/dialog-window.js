import GLib from "gi://GLib";
import Gtk from "gi://Gtk?version=4.0";
import WebKit from "gi://WebKit?version=6.0";
import { programArgs } from "system";

const [appId, url] = programArgs;

GLib.set_prgname(appId);
Gtk.init();

const loop = new GLib.MainLoop(null, false);
const view = new WebKit.WebView();
const window = new Gtk.Window({
  title: appId,
  default_width: 1080,
  default_height: 720,
  child: view,
});

view.connect("notify::title", () => {
  window.title = view.title || appId;
});
view.connect("decide-policy", (_view, decision, type) => {
  if (type !== WebKit.PolicyDecisionType.NEW_WINDOW_ACTION) return false;
  const uri = decision.navigation_action.get_request().get_uri();
  decision.ignore();
  const launcher = new Gtk.UriLauncher({ uri });
  launcher.launch(window, null, (_launcher, result) => {
    try {
      launcher.launch_finish(result);
    } catch (error) {
      logError(error, `cannot open ${uri}`);
    }
  });
  return true;
});
view.connect("close", () => window.close());
window.connect("close-request", () => {
  loop.quit();
  return false;
});

view.load_uri(url);
window.present();
loop.run();
