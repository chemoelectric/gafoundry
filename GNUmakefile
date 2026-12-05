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

CALM1 = calm1
CALM1_R7RS = $(CALM1) --comment-style=r7rs
CALM1_FLAGS = \
	-D'PACKAGE=$(PACKAGE)' \
	-D'VERSION=$(VERSION)' \
	-D'COPYRIGHT=$(COPYRIGHT)'

CHICKEN_INSTALL = chicken-install
CHICKEN_UNINSTALL = chicken-uninstall
CHICKEN_COMPILE = \
	$(CHICKEN_INSTALL) -n 2>&1 | \
	  sed -e '/^Warning: indirect export of syntax binding in module/d' \
	      -e '/^[[:space:]]*$$/d'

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
		gafoundry-lib/blade.sld \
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

all:: g25spec2gaspec
g25spec2gaspec: \
		gafoundry.egg \
		g25spec2gaspec.scm \
		gafoundry-lib/g25spec2gaspec.sld \
		$(LIBRARY_SRC)
	$(CHICKEN_COMPILE)
clean:: ; -rm -f g25spec2gaspec

all:: gaspec2gadesign
gaspec2gadesign: \
		gafoundry.egg \
		gaspec2gadesign.scm \
		gafoundry-lib/gaspec2gadesign.sld \
		$(LIBRARY_SRC)
	$(CHICKEN_COMPILE)
clean:: ; -rm -f gaspec2gadesign

all:: gacalc
gacalc: \
		gafoundry.egg \
		gacalc.scm \
		gafoundry-lib/gacalc.sld \
		$(LIBRARY_SRC)
	$(CHICKEN_COMPILE)
clean:: ; -rm -f gacalc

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

#gafoundry-lib/prec.sld: gafoundry-lib/replacements-for-slib.scm
#gafoundry-lib/prec.sld: gafoundry-lib/alist.scm
#gafoundry-lib/prec.sld: gafoundry-lib/strsrch.scm
#gafoundry-lib/prec.sld: gafoundry-lib/prec.scm
#all:: gafoundry-lib/prec.sld
#maintainer-clean:: ; -rm -f gafoundry-lib/prec.sld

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

gafoundry-lib/blade.sld: gafoundry-lib/uc-string-macros.calm1
all:: gafoundry-lib/blade.sld
maintainer-clean:: ; -rm -f gafoundry-lib/blade.sld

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

.PHONY: install
install:: g25spec2gaspec
	$(CHICKEN_INSTALL) -s

.PHONY: uninstall
uninstall::
	$(CHICKEN_UNINSTALL) -s -force gafoundry

.PHONY: test install-check
test install-check::
	$(CHICKEN_INSTALL) -s -test

.PHONY: unit-test
unit-test:: unit-tests/unit-test-uc-string.scm \
			gafoundry-lib/uc-string.sld
	unit-tests/unit-test-uc-string.scm $(UNIT_TEST_PRETTY)

clean::
	-rm -f gafoundry.build.sh
	-rm -f gafoundry.install.sh
	-rm -f gafoundry-lib.*.{c,o,so,link,import.scm}
