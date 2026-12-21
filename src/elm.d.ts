// Types for what vite-plugin-elm exports from an .elm import.
declare module "*.elm" {
  export const Elm: {
    readonly Main: {
      init: (options: {
        readonly node: HTMLElement | null;
        readonly flags: {
          readonly randomSeed: number;
          readonly session: string | null;
        };
      }) => {
        readonly ports: {
          readonly warnBeforeLeaving: {
            subscribe: (callback: (unsaved: boolean) => void) => void;
          };
          readonly storeSession: {
            subscribe: (callback: (session: string) => void) => void;
          };
        };
      };
    };
  };
}
