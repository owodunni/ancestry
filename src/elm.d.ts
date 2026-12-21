// Types for what vite-plugin-elm exports from an .elm import.
declare module "*.elm" {
  export const Elm: {
    readonly Main: {
      init: (options: {
        readonly node: HTMLElement | null;
        readonly flags: number;
      }) => {
        readonly ports: {
          readonly warnBeforeLeaving: {
            subscribe: (callback: (unsaved: boolean) => void) => void;
          };
        };
      };
    };
  };
}
