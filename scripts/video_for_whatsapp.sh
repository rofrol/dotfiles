#!/usr/bin/env bash
#
# Make a video that WhatsApp, Messenger and macOS Finder show as a video:
# MP4 with H.264 (yuv420p), AAC and the moov atom at the start. Input that is
# already like that is only remuxed; anything else is re-encoded at constant
# quality (CRF).
#
# Usage:
#   video_for_whatsapp.sh [--max-mb N] [--crf N] [--preset NAME] [--30fps] [-o OUT] input...
#
#   --max-mb N     Keep the output within N MB (10^6 bytes): the video bitrate
#                  is capped to fit the length. A file that still does not
#                  fit is not written. WhatsApp shows videos up to 64 MB.
#                  A long video gets a low bitrate and looks worse.
#   --crf N        Quality, lower is better and bigger. Default 18.
#   --preset NAME  x264 preset. Default slow.
#   --30fps        Small and fast: always re-encode to 30 fps, 1280 px wide,
#                  128k audio; defaults --crf 23 --preset veryfast.
#   -o OUT         Output path, with a single input only.
#
# Without -o the output is <input>_wa.mp4 (<input>.whatsapp.30fps.mp4 with
# --30fps). The script writes OUT.<time>.<pid>.temp and renames it when ffmpeg
# succeeds, so a failure leaves an old OUT as it was.
#
# Needs ffmpeg and ffprobe (brew install ffmpeg; sudo apt install ffmpeg).
# In a macOS Automator Quick Action set PATH in ~/.zshenv.

set -euo pipefail

die() {
    echo "Error: $*" >&2
    exit 1
}

usage() {
    echo "Usage: $0 [--max-mb N] [--crf N] [--preset NAME] [--30fps] [-o OUT] <input_video>..." >&2
    exit 1
}

CRF="" PRESET="" MAX_MB="" OUTPUT="" FPS30=false
FORWARD=() INPUTS=()

while [[ $# -gt 0 ]]; do
    case "$1" in
        --crf) CRF="${2:?--crf needs a value}"; FORWARD+=("$1" "$2"); shift 2 ;;
        --preset) PRESET="${2:?--preset needs a value}"; FORWARD+=("$1" "$2"); shift 2 ;;
        --max-mb) MAX_MB="${2:?--max-mb needs a value}"; FORWARD+=("$1" "$2"); shift 2 ;;
        --30fps) FPS30=true; FORWARD+=("$1"); shift ;;
        -o|--output) OUTPUT="${2:?-o needs a path}"; shift 2 ;;
        --) shift; INPUTS+=("$@"); break ;;
        -*) echo "Unknown option: $1" >&2; usage ;;
        *) INPUTS+=("$1"); shift ;;
    esac
done

[[ ${#INPUTS[@]} -gt 0 ]] || usage
[[ -z "$MAX_MB" || "$MAX_MB" =~ ^[1-9][0-9]*$ ]] || die "--max-mb needs a whole number of MB"

# Several inputs: one run per file, so a failure does not stop the others.
if [[ ${#INPUTS[@]} -gt 1 ]]; then
    [[ -z "$OUTPUT" ]] || die "-o works only with a single input"
    STATUS=0
    for f in "${INPUTS[@]}"; do
        "$0" ${FORWARD[@]+"${FORWARD[@]}"} -- "$f" || { echo "FAILED: $f" >&2; STATUS=1; }
    done
    exit "$STATUS"
fi

INPUT="${INPUTS[0]}"
[[ -f "$INPUT" ]] || die "input file not found: $INPUT"
command -v ffmpeg >/dev/null && command -v ffprobe >/dev/null || die "ffmpeg/ffprobe not found"

if [[ "$FPS30" == true ]]; then
    CRF="${CRF:-23}" PRESET="${PRESET:-veryfast}"
    OUTPUT="${OUTPUT:-${INPUT%.*}.whatsapp.30fps.mp4}"
else
    CRF="${CRF:-18}" PRESET="${PRESET:-slow}"
    OUTPUT="${OUTPUT:-${INPUT%.*}_wa.mp4}"
fi

# Keep option-like relative paths safe for rm and mv.
case "$OUTPUT" in
    /*|./*|../*) ;;
    *) OUTPUT="./$OUTPUT" ;;
esac
[[ ! -d "$OUTPUT" && ! "$INPUT" -ef "$OUTPUT" ]] || die "output must be a file distinct from the input: $OUTPUT"

probe() {
    ffprobe -v error "$@" -of csv=p=0 "$INPUT"
}

VCODEC=$(probe -select_streams v:0 -show_entries stream=codec_name)
PIXFMT=$(probe -select_streams v:0 -show_entries stream=pix_fmt)
ACODEC=$(probe -select_streams a:0 -show_entries stream=codec_name)

# Unique per run; created exclusively, so a leftover or a symlink of the same
# name is neither overwritten nor followed.
TEMP="${OUTPUT}.$(date +%Y%m%d-%H%M%S).$$.temp"
(set -o noclobber; : > "$TEMP") || die "cannot create temporary output: $TEMP"
trap 'rm -f "$TEMP"' EXIT
trap 'exit 129' HUP
trap 'exit 130' INT
trap 'exit 143' TERM

LIMIT=0
[[ -z "$MAX_MB" ]] || LIMIT=$((MAX_MB * 1000000))

size_of() {
    wc -c < "$1" | tr -d ' '
}

if [[ "$FPS30" == false && "$VCODEC" == h264 && "$PIXFMT" == yuv420p
      && ( -z "$ACODEC" || "$ACODEC" == aac )
      && ( "$LIMIT" -eq 0 || $(size_of "$INPUT") -le "$LIMIT" ) ]]; then
    echo "Remuxing $INPUT -> $OUTPUT (no re-encode)"
    VIDEO=(-c copy)
    AUDIO=()
else
    echo "Encoding $INPUT -> $OUTPUT (CRF $CRF, preset $PRESET${MAX_MB:+, at most $MAX_MB MB})"
    VIDEO=(-c:v libx264 -profile:v high -preset "$PRESET" -crf "$CRF" -pix_fmt yuv420p)
    AUDIO_KBPS=192
    [[ "$FPS30" == false && "$LIMIT" -eq 0 ]] || AUDIO_KBPS=128
    AUDIO=(-c:a aac -b:a "${AUDIO_KBPS}k")
    [[ "$FPS30" == false ]] || VIDEO+=(-vf "fps=30,scale=1280:-2")
    if [[ "$LIMIT" -gt 0 ]]; then
        DURATION=$(probe -show_entries format=duration)
        [[ -n "$ACODEC" ]] || AUDIO_KBPS=0
        # x264 may exceed -maxrate by up to -bufsize (2 s of it) over the
        # whole file, hence the +2; 3% is left for the container.
        MAXRATE=$(awk -v l="$LIMIT" -v d="$DURATION" -v a="$AUDIO_KBPS" \
            'BEGIN { if (d > 0) printf "%d", (l * 8 * 0.97 - a * 1000 * d) / (d + 2) }')
        [[ "$MAXRATE" =~ ^[0-9]+$ && "$MAXRATE" -ge 100000 ]] ||
            die "the video is too long for $MAX_MB MB (under 100 kb/s left for the picture)"
        VIDEO+=(-maxrate "$MAXRATE" -bufsize "$((MAXRATE * 2))")
    elif [[ "$FPS30" == false && "$ACODEC" == aac ]]; then
        AUDIO=(-c:a copy)
    fi
fi

ffmpeg -y -loglevel error -stats -i "$INPUT" \
    "${VIDEO[@]}" ${AUDIO[@]+"${AUDIO[@]}"} \
    -movflags +faststart -f mp4 "$TEMP"

if [[ "$LIMIT" -gt 0 && $(size_of "$TEMP") -gt "$LIMIT" ]]; then
    die "the result is over $MAX_MB MB, nothing written; try a smaller --max-mb"
fi

mv -f "$TEMP" "$OUTPUT"
echo "Done. Output written to: $OUTPUT"
