#!/usr/bin/env bash
# Builds the web site of the RacketScript examples of Scheme+ : the Scheme+ programs compiled to JavaScript by
# racks (RacketScript) and the pages of web/ , in the directory site/ (or the directory given with -o).
#
# Usage : ./build.sh [-o directory] [--serve [port]]
#   --serve : then serves the site on http://localhost:port (8000 by default) , to open in a web browser
#             (the JavaScript modules do not load from a file:// page) ; Ctrl+C stops the server.
#
# Needs : racketscript (raco pkg install racketscript) , node , and python3 for --serve.
#
# racks writes the JavaScript of the modules of Scheme+ next to its build directory (the path from this directory to
# Scheme+ , ../../) : the build directory is site/js , so they land in site/ , next to the pages : publish the whole
# directory site/ .

set -eu
cd "$(dirname "$0")"

site=site
serve=no
port=8000
while [ $# -gt 0 ]; do
  case "$1" in
    -o) site=$2 ; shift 2 ;;
    --serve) serve=yes ; shift
             if [ $# -gt 0 ] && [[ "$1" =~ ^[0-9]+$ ]]; then port=$1 ; shift ; fi ;;
    *) echo "usage : ./build.sh [-o directory] [--serve [port]]" >&2 ; exit 2 ;;
  esac
done

RACKS=${RACKS:-$(command -v racks || ls ~/.local/share/racket/*/bin/racks 2>/dev/null | tail -1)}
if [ -z "$RACKS" ] || [ ! -x "$RACKS" ]; then
  echo "racks not found : raco pkg install racketscript (or set RACKS)" >&2
  exit 2
fi

# racks reads the compiled files of the modules without compiling them again : compile them first
raco make tour+.rkt mandelbrot+.rkt mandelbrot-canvas+.rkt mandelbrot-complex-canvas+.rkt

mkdir -p "$site/js" "$site/complex/js"
log=$(mktemp) # the messages of racks , kept only if it fails
for program in tour+.rkt mandelbrot-canvas+.rkt; do
  echo "racks : $program"
  "$RACKS" -d "$site/js" "$program" > "$log" 2>&1 || { echo "racks failed on $program : see $log" >&2 ; exit 1 ; }
done
# the complex numbers need the numbers of Scheme (--scheme-numbers) : another runtime of RacketScript , so another
# directory (site/complex/js , the modules of Scheme+ in site/complex/)
echo "racks --scheme-numbers : mandelbrot-complex-canvas+.rkt"
"$RACKS" --scheme-numbers -d "$site/complex/js" mandelbrot-complex-canvas+.rkt > "$log" 2>&1 ||
  { echo "racks failed on mandelbrot-complex-canvas+.rkt : see $log" >&2 ; exit 1 ; }
rm -f "$log"

# the cache of racks is not needed by the pages , and it holds the paths of this computer
rm -r "$site/js/cache" "$site/complex/js/cache"

# the pages , with the source code of the examples (the lines <!-- source file.rkt --> , see highlight.rkt)
for page in index.html tour.html mandelbrot.html mandelbrot-complex.html; do
  racket highlight.rkt "web/$page" > "$site/$page"
done
cp ../../scribblings/racketscript-logo.png "$site/"
echo "site built in $site/ : index.html , tour.html , mandelbrot.html , mandelbrot-complex.html"

if [ $serve = yes ]; then
  echo "open http://localhost:$port/index.html in a web browser (Ctrl+C stops the server)"
  cd "$site"
  exec python3 -m http.server "$port" --bind 127.0.0.1
fi
