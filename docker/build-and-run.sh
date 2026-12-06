#!/bin/bash
set -euo pipefail

# Build and run the website in Docker, see README.md.
# Works from any current directory.

cd "$(dirname "$0")"
docker compose up --build
