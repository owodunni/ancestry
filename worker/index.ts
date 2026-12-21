import { DurableObject } from "cloudflare:workers";

interface Env {
  readonly ROOM: DurableObjectNamespace<Room>;
}

/** One shared tree: passes each message on to everyone else in the room.
 * Messages are encrypted with a key the relay never sees, and nothing is
 * stored, so the open copies are where the tree lives. */
export class Room extends DurableObject<Env> {
  override fetch(): Response {
    const [client, server] = Object.values(new WebSocketPair());
    if (client === undefined || server === undefined) {
      throw new Error("WebSocketPair has two ends");
    }
    this.ctx.acceptWebSocket(server);
    return new Response(null, { status: 101, webSocket: client });
  }

  override webSocketMessage(
    sender: WebSocket,
    message: string | ArrayBuffer,
  ): void {
    for (const socket of this.ctx.getWebSockets()) {
      if (socket !== sender) {
        socket.send(message);
      }
    }
  }

  override webSocketClose(socket: WebSocket, code: number): void {
    socket.close(code);
  }
}

const roomPath = /^\/rooms\/([\w-]{20,64})$/;

export default {
  fetch(request, env): Response | Promise<Response> {
    const room = roomPath.exec(new URL(request.url).pathname)?.[1];
    if (room === undefined) {
      return new Response("Not found", { status: 404 });
    }
    if (request.headers.get("Upgrade") !== "websocket") {
      return new Response("Expected a WebSocket", { status: 426 });
    }
    return env.ROOM.getByName(room).fetch(request);
  },
} satisfies ExportedHandler<Env>;
