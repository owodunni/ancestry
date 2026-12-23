declare module "*.elm" {
  interface Subscription<T> {
    subscribe: (callback: (value: T) => void) => void;
  }

  export const Elm: {
    readonly Main: {
      init: (options: {
        readonly node: HTMLElement | null;
        readonly flags: {
          readonly randomSeed: number;
          readonly storedSession: string | null;
          readonly room: string | null;
          readonly driveAvailable: boolean;
        };
      }) => {
        readonly ports: {
          readonly warnBeforeLeaving: Subscription<boolean>;
          readonly storeSession: Subscription<string>;
          readonly storeMedia: Subscription<Record<string, string>>;
          readonly loadMedia: Subscription<string[]>;
          readonly mediaLoaded: {
            send: (files: Record<string, string>) => void;
          };
          readonly resizePhoto: Subscription<{
            person: string;
            dataUrl: string;
          }>;
          readonly photoResized: {
            send: (answer: {
              person: string;
              photo: { path: string; dataUrl: string } | null;
            }) => void;
          };
          readonly shareTree: Subscription<null>;
          readonly copyToClipboard: Subscription<string>;
          readonly stopSharing: Subscription<null>;
          readonly sendToRoom: Subscription<string[]>;
          readonly joinedRoom: { send: (link: string) => void };
          readonly receivedFromRoom: { send: (text: string) => void };
          readonly dialogClosed: { send: (nothing: null) => void };
          readonly savePictureAsSvg: Subscription<string>;
          readonly printPicture: Subscription<{
            name: string;
            pages: {
              pageWidth: number;
              pageHeight: number;
              trim: number;
              columns: number;
              rows: number;
            };
          }>;
          readonly showDialog: Subscription<boolean>;
          readonly loadDriveScripts: Subscription<null>;
          readonly openFromDrive: Subscription<null>;
          readonly signInToDrive: Subscription<null>;
          readonly exportToDrive: Subscription<{
            name: string;
            dataUrl: string;
          }>;
          readonly fileFromDrive: { send: (file: File) => void };
          readonly signedInToDrive: { send: (nothing: null) => void };
          readonly exportedToDrive: {
            send: (file: { name: string; link: string }) => void;
          };
          readonly driveStopped: {
            send: (stopped: { problem: string | null }) => void;
          };
        };
      };
    };
  };
}
