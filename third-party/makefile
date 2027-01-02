#
# creates copies of only the needed files from the third-party repos and resources.
#
SHELL := $(shell which bash)

support := ../resource/decker/support/vendor
third := $(shell realpath .)

upgrade: reveal.js highlight.js fontawesome videojs d3 purify marked socketio wordcloud confetti chartjs codapi-js codejar highlight mathjax 

d3:
	@echo "Update d3 and d3-sankey"
	@rsync d3.v6.min.js d3-sankey.min.js $(support)

purify:
	@echo "Update DOMPurify"
	@rsync purify.min.js $(support)

marked:
	@echo "Update marked"
	@rsync marked.esm.js $(support)

socketio:
	@echo "Update socket.io client"
	@mkdir -p $(support)/socket.io
	@rsync --delete -r socket.io/ $(support)/socket.io/

wordcloud:
	@echo "Update wordcloud2"
	@rsync wordcloud2.js $(support)

confetti:
	@echo "Update confetti"
	@rsync confetti.min.js $(support)

videojs:
	@echo "Update video.js"
	@mkdir -p $(support)/videojs
	@rsync video.js/* $(support)/videojs

mathjax:
	@echo "Update mathjax and mathjax-fonts"
	@mkdir -p $(support)/mathjax
	@for i in tex-svg-nofont.js a11y/ input/ output/ sre/ ui/; do \
		rsync --recursive --delete $(third)/MathJax/$$i $(support)/mathjax/$$i; \
	done
	@(cd mathjax-fonts; v=$$(node -p "require('../MathJax/package.json').version"); \
		npm install --save-exact @mathjax/mathjax-{asana,fira,newcm,tex}-font@$$v)
	@mkdir -p $(support)/mathjax-fonts
	@rsync --recursive --delete $(third)/mathjax-fonts/node_modules/@mathjax/* $(support)/mathjax-fonts/

reveal.js:
	@echo "Update reveal.js"
	@mkdir -p $(support)/reveal
	@rsync --recursive --delete $(third)/reveal.js/dist $(support)/reveal/
	@rsync --recursive --delete $(third)/reveal.js/plugin $(support)/reveal/

highlight.js:
	@echo "Update highlight.js"
	@mkdir -p $(support)/css
	@rsync $(third)/highlight.js/*.css $(support)/css/

fontawesome:
	@echo "Update FontAwesome"
	@mkdir -p $(support)/fontawesome $(support)/fontawesome/css
	@for i in css/all.css webfonts/; do \
		rsync --recursive --delete $(third)/Font-Awesome/js-packages/@fortawesome/fontawesome-free/$$i $(support)/fontawesome/$$i; \
	done

chartjs:
	@echo "Update Chart.js"
	@mkdir -p $(support)/chartjs
	@rsync chart.js/dist/chart.umd.js $(support)/chartjs/

codapi-js:
	@echo "Update CodeAPI"
	@(cd codapi-js; npm install; make)
	@mkdir -p $(support)/codapi-js
	@rsync -r codapi-js/dist/* $(support)/codapi-js

codejar:
	@echo "Update codejar"
	@(cd codejar; npm run build)
	@mkdir -p $(support)/codejar
	@rsync -r codejar/dist/* $(support)/codejar

highlight:
	@echo "Update highlight css"
	@mkdir -p $(support)/highlight
	@rsync -r --delete highlight/ $(support)/highlight/

.PHONY: upgrade clean prepare fontawesome reveal.js highlight.js mathjax videojs d3 purify marked socketio wordcloud confetti chartjs codapi-js codejar highlight
