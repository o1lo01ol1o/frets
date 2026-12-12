declare module "@stringsync/musicxml" {
  export type MusicXmlRenderOptions = {
    highlightVoices?: string[];
    background?: string;
    staffColor?: string;
    measureNumbers?: boolean;
  };

  export function renderMusicXML(
    container: HTMLElement,
    musicXml: string,
    options?: MusicXmlRenderOptions
  ): void;

  export const VERSION: string | undefined;
}
