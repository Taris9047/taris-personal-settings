#!/usr/bin/env bash
set -euo pipefail

# Usage:
#   ./merge_dvds.sh
#   ./merge_dvds.sh -d /path/to/rips -e avi -l ko,en,und --tool auto
#   ./merge_dvds.sh --cleanup

ROOT_DIR="."
EXT="avi"
LANGS="ko,en,und"
CLEANUP=0
TOOL_MODE="auto"   # auto | mkvmerge | ffmpeg

while [[ $# -gt 0 ]]; do
  case "$1" in
    -d|--dir) ROOT_DIR="$2"; shift 2 ;;
    -e|--ext) EXT="$2"; shift 2 ;;
    -l|--langs) LANGS="$2"; shift 2 ;;
    --tool) TOOL_MODE="$2"; shift 2 ;;
    --cleanup|--delete-originals) CLEANUP=1; shift ;;
    -h|--help)
      echo "Usage: $0 [-d dir] [-e ext] [-l langs] [--tool auto|mkvmerge|ffmpeg] [--cleanup]"
      exit 0
      ;;
    *) echo "Unknown option: $1" >&2; exit 1 ;;
  esac
done

if [[ ! -d "$ROOT_DIR" ]]; then
  echo "Error: Directory '$ROOT_DIR' does not exist." >&2
  exit 1
fi

HAS_MKVMERGE=0
HAS_FFMPEG=0
HAS_FFPROBE=0
HAS_PYTHON3=0

command -v mkvmerge >/dev/null 2>&1 && HAS_MKVMERGE=1
command -v ffmpeg   >/dev/null 2>&1 && HAS_FFMPEG=1
command -v ffprobe  >/dev/null 2>&1 && HAS_FFPROBE=1
command -v python3  >/dev/null 2>&1 && HAS_PYTHON3=1

ACTIVE_TOOL=""
case "$TOOL_MODE" in
  auto)
    if [[ "$HAS_MKVMERGE" -eq 1 ]]; then
      ACTIVE_TOOL="mkvmerge"
    elif [[ "$HAS_FFMPEG" -eq 1 ]]; then
      ACTIVE_TOOL="ffmpeg"
    else
      echo "Error: Neither 'mkvmerge' nor 'ffmpeg' was found in PATH." >&2
      echo "Install MKVToolNix (mkvmerge) or FFmpeg (ffmpeg) and try again." >&2
      exit 1
    fi
    ;;
  mkvmerge)
    if [[ "$HAS_MKVMERGE" -ne 1 ]]; then
      echo "Error: --tool mkvmerge requested, but 'mkvmerge' is not installed." >&2
      exit 1
    fi
    ACTIVE_TOOL="mkvmerge"
    ;;
  ffmpeg)
    if [[ "$HAS_FFMPEG" -ne 1 ]]; then
      echo "Error: --tool ffmpeg requested, but 'ffmpeg' is not installed." >&2
      exit 1
    fi
    ACTIVE_TOOL="ffmpeg"
    ;;
  *)
    echo "Error: Invalid --tool '$TOOL_MODE' (use auto, mkvmerge, or ffmpeg)." >&2
    exit 1
    ;;
esac

# Normalize requested languages (default: ko,en,und -> kor,eng,und)
IFS=',' read -ra RAW_LANGS <<< "$LANGS"
WANTED_CODES=()
for l in "${RAW_LANGS[@]}"; do
  l="${l// /}"
  l="${l,,}"
  [[ -n "$l" ]] && WANTED_CODES+=("$l")
done

lang_matches_wanted() {
  local raw="${1,,}"
  local norm
  case "$raw" in
    ""|"und") norm="und" ;;
    "ko"|"kor") norm="kor" ;;
    "en"|"eng") norm="eng" ;;
    "ja"|"jpn") norm="jpn" ;;
    "zh"|"chi"|"zho") norm="chi" ;;
    *) norm="$raw" ;;
  esac

  local w w_norm
  for w in "${WANTED_CODES[@]}"; do
    case "$w" in
      ""|"und") w_norm="und" ;;
      "ko"|"kor") w_norm="kor" ;;
      "en"|"eng") w_norm="eng" ;;
      "ja"|"jpn") w_norm="jpn" ;;
      "zh"|"chi"|"zho") w_norm="chi" ;;
      *) w_norm="$w" ;;
    esac
    if [[ "$norm" == "$w_norm" || "$raw" == "$w" ]]; then
      return 0
    fi
  done
  return 1
}

select_sub_ids_mkvmerge() {
  local idx_file="$1"
  if [[ "$HAS_PYTHON3" -eq 1 ]]; then
    mkvmerge -J "$idx_file" 2>/dev/null | python3 -c '
import json, sys

wanted = set(sys.argv[1:])
data = json.load(sys.stdin)

alias = {
    "ko": "kor", "kor": "kor",
    "en": "eng", "eng": "eng",
    "ja": "jpn", "jpn": "jpn",
    "zh": "chi", "chi": "chi", "zho": "chi",
    "": "und", "und": "und"
}
wanted_norm = {alias.get(w.lower(), w.lower()) for w in wanted} | {w.lower() for w in wanted}

for t in data.get("tracks", []):
    if t.get("type") != "subtitles":
        continue
    props = t.get("properties", {})
    tid = t.get("id")
    lang = (props.get("language_ietf") or props.get("language") or "").strip().lower()
    norm = alias.get(lang, lang)
    if norm in wanted_norm or lang in wanted_norm:
        print(tid)
' "${WANTED_CODES[@]}"
  else
    mkvmerge -J "$idx_file" 2>/dev/null | awk '
      /"type": "subtitles"/ { in_sub=1; id=""; lang="" }
      in_sub && /"id":/ { gsub(/[^0-9]/, "", $2); id=$2 }
      in_sub && /"language":/ {
        gsub(/.*"language":[[:space:]]*"|".*/, "", $0)
        lang=tolower($0)
      }
      in_sub && /\}/ {
        if (id != "") print id "\t" lang
        in_sub=0
      }
    ' | while IFS=$'\t' read -r tid clang; do
      lang_matches_wanted "$clang" && echo "$tid"
    done
  fi
}

run_mkvmerge_job() {
  local video="$1"
  local idx_file="$2"
  local sub_file="$3"
  local out_file="$4"

  local cmd=(mkvmerge -o "$out_file" "$video")
  local status="no idx/sub pair"

  if [[ -f "$idx_file" && -f "$sub_file" ]]; then
    local keep_ids=()
    mapfile -t keep_ids < <(select_sub_ids_mkvmerge "$idx_file")
    if [[ "${#keep_ids[@]}" -gt 0 ]]; then
      local id_csv
      id_csv="$(IFS=','; echo "${keep_ids[*]}")"
      cmd+=(--subtitle-tracks "$id_csv" "$idx_file")
      status="mkvmerge sub tracks [$id_csv]"
    else
      status="mkvmerge idx+sub found, 0 matching tracks"
    fi
  fi

  echo "Merging: $video -> $out_file ($status)"
  "${cmd[@]}" >/dev/null
}

run_ffmpeg_job() {
  local video="$1"
  local idx_file="$2"
  local sub_file="$3"
  local out_file="$4"

  local cmd=(ffmpeg -hide_banner -loglevel error -y -i "$video")
  local map_args=(-map 0:v -map 0:a?)
  local sub_args=()
  local kept_count=0
  local status="no idx/sub pair"

  if [[ -f "$idx_file" && -f "$sub_file" && "$HAS_FFPROBE" -eq 1 ]]; then
    cmd+=(-i "$idx_file")
    while IFS='|' read -r s_idx s_lang; do
      [[ -z "$s_idx" ]] && continue
      if lang_matches_wanted "$s_lang"; then
        map_args+=(-map "1:s:$s_idx")
        local out_lang="${s_lang,,}"
        [[ -z "$out_lang" ]] && out_lang="und"
        sub_args+=("-metadata:s:s:$kept_count" "language=$out_lang")
        ((kept_count++))
      fi
    done < <(
      ffprobe -v error -select_streams s \
        -show_entries stream=index:stream_tags=language \
        -of csv=p=0 "$idx_file" 2>/dev/null || true
    )

    if [[ "$kept_count" -gt 0 ]]; then
      sub_args+=(-c:s dvd_subtitle)
      status="ffmpeg sub tracks ($kept_count matched)"
    else
      status="ffmpeg idx+sub found, 0 matching tracks"
    fi
  elif [[ -f "$idx_file" && -f "$sub_file" ]]; then
    cmd+=(-i "$idx_file")
    map_args+=(-map "1:s?")
    sub_args+=(-c:s dvd_subtitle)
    status="ffmpeg idx+sub (ffprobe unavailable, unfiltered)"
  fi

  echo "Merging: $video -> $out_file ($status)"
  if ! "${cmd[@]}" "${map_args[@]}" -c:v copy -c:a copy "${sub_args[@]}" "$out_file"; then
    rm -f -- "$out_file"
    echo "  Warning: subtitle muxing failed for $video; muxing video/audio only." >&2
    ffmpeg -hide_banner -loglevel error -y -i "$video" -map 0:v -map 0:a? -c:v copy -c:a copy "$out_file"
  fi
}

FOUND_VIDEOS=0
PAIRED_COUNT=0
MERGED_COUNT=0
SKIPPED_COUNT=0
CLEANED_COUNT=0

echo "Scanning '$ROOT_DIR' recursively for *.$EXT (muxer: $ACTIVE_TOOL)..."

while IFS= read -r -d '' video; do
  ((FOUND_VIDEOS++))

  base_no_ext="${video%.*}"
  out_file="$base_no_ext.mkv"
  idx_file="$base_no_ext.idx"
  sub_file="$base_no_ext.sub"

  has_pair=0
  if [[ -f "$idx_file" && -f "$sub_file" ]]; then
    has_pair=1
    ((PAIRED_COUNT++))
  fi

  if [[ -s "$out_file" ]]; then
    echo "Skipping (already exists): $out_file"
    ((SKIPPED_COUNT++))
    continue
  fi

  if [[ "$video" == "$out_file" ]]; then
    echo "Skipping (source is already .mkv): $video"
    ((SKIPPED_COUNT++))
    continue
  fi

  if [[ "$ACTIVE_TOOL" == "mkvmerge" ]]; then
    run_mkvmerge_job "$video" "$idx_file" "$sub_file" "$out_file"
  else
    run_ffmpeg_job "$video" "$idx_file" "$sub_file" "$out_file"
  fi

  if [[ -s "$out_file" ]]; then
    ((MERGED_COUNT++))
    if [[ "$CLEANUP" -eq 1 ]]; then
      rm -f -- "$video"
      [[ -f "$idx_file" ]] && rm -f -- "$idx_file"
      [[ -f "$sub_file" ]] && rm -f -- "$sub_file"
      ((CLEANED_COUNT++))
      echo "  Cleaned up source files for $base_no_ext"
    fi
  fi
done < <(find "$ROOT_DIR" -type f -iname "*.$EXT" -print0 | sort -z)

if [[ "$FOUND_VIDEOS" -eq 0 ]]; then
  echo "No *.$EXT files found under '$ROOT_DIR'. Nothing to merge."
  exit 0
fi

if [[ "$PAIRED_COUNT" -eq 0 ]]; then
  echo "Note: Found $FOUND_VIDEOS *.$EXT file(s), but no matching .idx/.sub subtitle pairs."
fi

echo "Summary: found=$FOUND_VIDEOS, idx+sub_pairs=$PAIRED_COUNT, merged=$MERGED_COUNT, skipped=$SKIPPED_COUNT, cleaned=$CLEANED_COUNT"
