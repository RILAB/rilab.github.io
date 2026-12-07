Rscript -e "rmarkdown::render_site()"
# render_site() renders every .md, ignoring _site.yml's exclude; AGENTS.md must never be built
rm -f AGENTS.html
