// The part of Chrome's Prompt API the app uses. TypeScript doesn't have it yet, and
// @types/dom-chromium-ai lacks the tool calls.
// https://webmachinelearning.github.io/prompt-api/

type LanguageModelMessageContent =
  | { type: "text"; value: string }
  | { type: "image" | "audio"; value: BufferSource }
  | { type: "tool-call"; value: LanguageModelToolCall }
  | { type: "tool-response"; value: LanguageModelToolSuccess };

interface LanguageModelMessage {
  role: "system" | "user" | "assistant";
  content: string | LanguageModelMessageContent[];
}

interface LanguageModelExpected {
  type: LanguageModelMessageContent["type"];
  languages?: string[];
}

interface LanguageModelCreateCoreOptions {
  expectedInputs?: LanguageModelExpected[];
  expectedOutputs?: LanguageModelExpected[];
  tools?: { name: string; description: string; inputSchema: object }[];
}

interface LanguageModelCreateOptions extends LanguageModelCreateCoreOptions {
  signal?: AbortSignal;
  monitor?: (monitor: EventTarget) => void;
  initialPrompts?: LanguageModelMessage[];
}

declare class LanguageModel extends EventTarget {
  static create(options?: LanguageModelCreateOptions): Promise<LanguageModel>;
  static availability(
    options?: LanguageModelCreateCoreOptions,
  ): Promise<"unavailable" | "downloadable" | "downloading" | "available">;
  append(input: LanguageModelMessage[], options?: { signal?: AbortSignal }): Promise<void>;
  promptStreaming(
    input: LanguageModelMessage[],
    options?: { signal?: AbortSignal },
  ): ReadableStream<string | LanguageModelMessageContent>;
  destroy(): void;
}

declare class LanguageModelToolCall {
  constructor(init: { callId: string; name: string; arguments: object });
  readonly callId: string;
  readonly name: string;
  readonly arguments: object | null;
}

declare class LanguageModelToolSuccess {
  constructor(init: { callId: string; name: string; result: { type: "text"; value: string }[] });
}
