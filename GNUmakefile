# Copyright © 2026 Barry Schwartz
#
# Permission is hereby granted, free of charge, to any person
# obtaining a copy of this software and associated documentation files
# (the "Software"), to deal in the Software without restriction,
# including without limitation the rights to use, copy, modify, merge,
# publish, distribute, sublicense, and/or sell copies of the Software,
# and to permit persons to whom the Software is furnished to do so,
# subject to the following conditions: The above copyright notice and
# this permission notice shall be included in all copies or
# substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
# EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
# MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
# NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
# BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
# ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
# CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.

.DELETE_ON_ERROR:
.DEFAULT_GOAL := default

PACKAGE = gafoundry
VERSION = 1.0.0
COPYRIGHT = "Copyright © 2026 Barry Schwartz\n"

prefix = /usr/local
bindir = $(prefix)/bin

CALM1 = calm1
CALM1_R7RS = $(CALM1) --comment-style=r7rs
CALM1_FLAGS = \
	-D'PACKAGE=$(PACKAGE)' \
	-D'VERSION=$(VERSION)' \
	-D'COPYRIGHT=$(COPYRIGHT)'

CHICKEN_INSTALL = chicken-install
CHICKEN_UNINSTALL = chicken-uninstall

GAUCHE = gosh
GAUCHE_INSTALLDIR = $(shell gauche-config --sitelibdir)

UNIT_TEST_PRETTY = pretty

.PHONY: default all clean maintainer-clean
default: all

%.sld: %.sld.calm1
	$(CALM1_R7RS) $(CALM1_FLAGS) $(<) -o $(@)

all:: gafoundry.egg
gafoundry.egg: gafoundry.egg.calm1
	$(CALM1) $(CALM1_FLAGS) $(<) -o $(@)

LIBRARY_SRC = \
		gafoundry-lib/g25spec2gaspec.sld \
		gafoundry-lib/gaspec2gadesign.sld \
		gafoundry-lib/version.sld \
		gafoundry-lib/xml-parse.sld \
		gafoundry-lib/format.sld \
		gafoundry-lib/match.sld \
		gafoundry-lib/snobol-match.sld \
		gafoundry-lib/snobol-char-set.sld \
		gafoundry-lib/uc-string.sld \
		gafoundry-lib/co-expression.sld \
		gafoundry-lib/combinators.sld \
		gafoundry-lib/notation.sld \
		gafoundry-lib/blade-product.sld \
		gafoundry-lib/ga-fundamentals.sld \
		gafoundry-lib/congruence-diagonalization.sld \
		gafoundry-lib/matrix-inversion.sld \
		gafoundry-lib/array.sld \
		gafoundry-lib/cut.sld \
		gafoundry-lib/population-vector.sld \
		gafoundry-lib/eager-comprehension.sld \
		gafoundry-lib/define-record-factory.sld \
		gafoundry-lib/parameters.sld

FOUNDRY_TOOLS = \
		g25spec2gaspec \
		gaspec2gadesign \
		gacalc

define make-foundry-tool
all:: $(1)
$(1): 	gafoundry.egg \
		$(1).scm \
		gafoundry-lib/$(1).sld \
		$(LIBRARY_SRC)
	$(CHICKEN_INSTALL) -n 2>&1 | \
	  sed -e '/^Warning: indirect export of syntax binding in module/d' \
	      -e '/^[[:space:]]*$$$$/d'
clean:: ; -rm -f $(1)
endef
$(foreach tool,$(FOUNDRY_TOOLS), \
	$(eval $(call make-foundry-tool,$(tool))))

gafoundry-lib/version.sld: GNUmakefile
all:: gafoundry-lib/version.sld
maintainer-clean:: ; -rm -f gafoundry-lib/version.sld

gafoundry-lib/format.sld: gafoundry-lib/format.scm
all:: gafoundry-lib/format.sld
maintainer-clean:: ; -rm -f gafoundry-lib/format.sld

gafoundry-lib/xml-parse.sld: gafoundry-lib/replacements-for-slib.scm
gafoundry-lib/xml-parse.sld: gafoundry-lib/alist.scm
gafoundry-lib/xml-parse.sld: gafoundry-lib/strsrch.scm
gafoundry-lib/xml-parse.sld: gafoundry-lib/xml-parse.scm
all:: gafoundry-lib/xml-parse.sld
maintainer-clean:: ; -rm -f gafoundry-lib/xml-parse.sld

gafoundry-lib/match.sld: gafoundry-lib/match.scm
all:: gafoundry-lib/match.sld
maintainer-clean:: ; -rm -f gafoundry-lib/match.sld

gafoundry-lib/uc-string.sld: gafoundry-lib/unicode0.body.scm
gafoundry-lib/uc-string.sld: gafoundry-lib/unicode4.body.scm
all:: gafoundry-lib/uc-string.sld
maintainer-clean:: ; -rm -f gafoundry-lib/uc-string.sld

gafoundry-lib/notation.sld: gafoundry-lib/uc-string-macros.calm1
all:: gafoundry-lib/notation.sld
maintainer-clean:: ; -rm -f gafoundry-lib/notation.sld

gafoundry-lib/ga-fundamentals.sld: gafoundry-lib/uc-string-macros.calm1
all:: gafoundry-lib/ga-fundamentals.sld
maintainer-clean:: ; -rm -f gafoundry-lib/ga-fundamentals.sld

gafoundry-lib/combinators.sld: gafoundry-lib/combinators-macros.calm1
all:: gafoundry-lib/combinators.sld
maintainer-clean:: ; -rm -f gafoundry-lib/combinators.sld

gafoundry-lib/cut.sld: gafoundry-lib/cut.scm
all:: gafoundry-lib/cut.sld
maintainer-clean:: ; -rm -f gafoundry-lib/cut.sld

gafoundry-lib/eager-comprehension.sld: gafoundry-lib/ec.scm
all:: gafoundry-lib/eager-comprehension.sld
maintainer-clean:: ; -rm -f gafoundry-lib/eager-comprehension.sld

.PHONY: install-chicken
install-chicken:: g25spec2gaspec gaspec2gadesign gacalc
	$(CHICKEN_INSTALL) -s

.PHONY: uninstall-chicken
uninstall-chicken::
	$(CHICKEN_UNINSTALL) -s -force gafoundry

.PHONY: install-check-chicken
install-check-chicken:: install-chicken
	$(CHICKEN_INSTALL) -s -test

.PHONY: install-gauche uninstall-gauche
install-gauche:: $(LIBRARY_SRC)
	gauchelibdir=$(GAUCHE_INSTALLDIR) && \
	mkdir -p $${gauchelibdir}/gafoundry-lib && \
	install -m 644 $(^) $${gauchelibdir}/gafoundry-lib
uninstall-gauche::
	-rm -f -R $${gauchelibdir}/gafoundry-lib
install-gauche:: $(FOUNDRY_TOOLS:%=%.scm)
	mkdir -p $(bindir) && \
	for f in $(^); do \
	  printf '#!/usr/bin/env -S %s -r7\n' $(GAUCHE) > $${f}.tmp && \
	  cat $${f} >> $${f}.tmp && \
	  install -m 755 $${f}.tmp $(bindir)/$${f/.scm/} && \
	  rm $${f}.tmp; \
	done
uninstall-gauche::
	-rm -f $(addprefix $(bindir)/,$(FOUNDRY_TOOLS))
clean:: $(FOUNDRY_TOOLS:%=%.scm.tmp)

.PHONY: unit-test
unit-test:: unit-tests/unit-test-uc-string.scm \
			gafoundry-lib/uc-string.sld
	unit-tests/unit-test-uc-string.scm $(UNIT_TEST_PRETTY)

clean::
	-rm -f gafoundry.build.sh
	-rm -f gafoundry.install.sh
	-rm -f gafoundry-lib.*.{c,o,so,link,import.scm}
