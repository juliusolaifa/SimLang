#!/usr/bin/env bash
set -euo pipefail
source qualification/rp09-first-look/download-second-input.sh

function download_rp09_third_inputs() {
  local path=$1
  local first_head=a8948ad9f2dc57834e090060e386aabf5c816830
  local second_head=7234eb67359e6abf1e14d5ae28933c8d6f570521
  download_rp09_artifact 18373580325 ffd23e5b9ba8ef01f9a3c3217d7d8d85b32b861d40c982b77f99a41ff812c0a6 53068511055 "$first_head" "$path/first"
  download_rp09_artifact 18376060434 1c9203c018e3ef94fdcf6056d5506d9d4b4e7912d1ef04863da82b10dd83526c 53074349751 "$second_head" "$path/second"
  download_rp09_artifact 18375379103 151456217622bb3852ceb24b1aa7659d9827728a273e1be40681e3b617d8d0e6 53074349751 "$second_head" "$path/second-anchor"
  download_rp09_artifact 18375479606 61285e00ba592dad52d0aa9c803c2719cbf278eb9fafe1845c938e53223f84de 53074349751 "$second_head" "$path/second-final"
}
