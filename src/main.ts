import "@fontsource/eb-garamond/400.css";
import "@fontsource/eb-garamond/400-italic.css";
import "@fontsource/eb-garamond/600.css";
import "@fontsource/eb-garamond/700.css";
import "@fontsource/inter/400.css";
import "@fontsource/inter/500.css";
import "@fontsource/inter/600.css";
import "./style.css";
import { Elm } from "./Main.elm";

Elm.Main.init({
  node: document.getElementById("app"),
  flags: crypto.getRandomValues(new Int32Array(1))[0] ?? 0,
});
