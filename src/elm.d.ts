// Types for what vite-plugin-elm exports from an .elm import.
declare module "*.elm" {
  export const Elm: {
    readonly Main: {
      init: (options: {
        readonly node: HTMLElement | null;
        readonly flags: {
          readonly randomSeed: number;
          readonly storedSession: string | null;
        };
      }) => {
        readonly ports: {
          readonly warnBeforeLeaving: {
            subscribe: (callback: (unsaved: boolean) => void) => void;
          };
          readonly storeSession: {
            subscribe: (callback: (session: string) => void) => void;
          };
          readonly storeMedia: {
            subscribe: (
              callback: (files: Record<string, string>) => void,
            ) => void;
          };
          readonly loadMedia: {
            subscribe: (callback: (paths: string[]) => void) => void;
          };
          readonly mediaLoaded: {
            send: (files: Record<string, string>) => void;
          };
          readonly resizePhoto: {
            subscribe: (
              callback: (request: { person: string; dataUrl: string }) => void,
            ) => void;
          };
          readonly photoResized: {
            send: (answer: {
              person: string;
              photo: { path: string; dataUrl: string } | null;
            }) => void;
          };
        };
      };
    };
  };
}
