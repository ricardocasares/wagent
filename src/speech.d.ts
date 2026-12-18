// The part of the Web Speech API's recognition in use. Chrome and Safari have it under its old name only.
interface Recognition {
  continuous: boolean;
  interimResults: boolean;
  lang: string;
  onresult: ((event: { results: ArrayLike<ArrayLike<{ transcript: string }>> }) => void) | null;
  onerror: ((event: { error: string; message: string }) => void) | null;
  onend: (() => void) | null;
  start(): void;
  abort(): void;
}

declare var webkitSpeechRecognition: { prototype: Recognition; new (): Recognition } | undefined;
