"""Pick the subtitle language from the video's original audio (used by ~/scripts/y)."""

from yt_dlp.postprocessor.common import PostProcessor


class OrigSubsPP(PostProcessor):
    """Polish subtitles for Polish original audio, English ones otherwise.

    "<lang>-orig" is YouTube's untranslated automatic track; plain "<lang>"
    (uploaded subtitles, or a translation) is only the fallback. Dubbed audio
    tracks do not count. Run with when=pre_process: yt-dlp has already chosen
    subtitles by then, so choose them again.
    """

    def run(self, info):
        audio = [f for f in info.get('formats') or []
                 if f.get('language') and f.get('acodec') != 'none']
        original = max(audio, key=lambda f: f.get('language_preference') or -1,
                       default={}).get('language') or info.get('language') or ''
        manual = info.get('subtitles') or {}
        automatic = info.get('automatic_captions') or {}
        # A single audio track may carry no language; a lone "-orig" names it.
        origs = [k[:-len('-orig')] for k in automatic if k.endswith('-orig')]
        if not original and len(origs) == 1:
            original = origs[0]
        base = 'pl' if original.split('-')[0] == 'pl' else 'en'

        lang = f'{base}-orig' if f'{base}-orig' in automatic else base

        self.to_screen(f'original audio: {original or "unknown"}, subtitles: {lang}')
        self._downloader.params['subtitleslangs'] = [lang]
        info['requested_subtitles'] = self._downloader.process_subtitles(
            info['id'], manual, automatic)
        return [], info
