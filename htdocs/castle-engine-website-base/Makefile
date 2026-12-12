.PHONY: default
default: castle-asciidoctor.css castle-bootstrap-cssgrid.css

# Both CSS files below use Dart Sass, https://sass-lang.com/install/ .

castle-asciidoctor.css: castle-asciidoctor.scss
	sass --style=compressed --no-source-map castle-asciidoctor.scss castle-asciidoctor.css

# Bootstrap's CSS Grid classes, see castle-bootstrap-cssgrid.scss.
# Needs node_modules/bootstrap (do "npm install" first).
castle-bootstrap-cssgrid.css: castle-bootstrap-cssgrid.scss node_modules/bootstrap/package.json
	sass --load-path=node_modules --style=compressed --no-source-map \
	  --quiet-deps --silence-deprecation=import \
	  castle-bootstrap-cssgrid.scss castle-bootstrap-cssgrid.css

.PHONY: clean
clean:
	rm -f castle-asciidoctor.css castle-bootstrap-cssgrid.css
