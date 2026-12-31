.PHONY: help clean install uninstall tests docs

help:
	@echo "Anatree : A Fast Data Structure for Anagrams"
	@echo "--------------------------------------------"
	@echo ""
	@echo "Targets"
	@echo "- help      : Prints this list of targets"
	@echo "- clean     : Remove all build artifacts"
	@echo "- install   : Install the library"
	@echo "- uninstall : Uninstalls the library"
	@echo "- docs      : Generate Doxygen documentation"
	@echo "- tests     : Compile and run unit tests"
	@echo "- coverage  : Compile and run unit tests with coverage"

# ============================================================================ #
#  CLEAN
# ============================================================================ #
clean:
	@rm -rf build

# ============================================================================ #
#  INSTALLATION INTO '/usr/local/include'
# ============================================================================ #
install:
	@mkdir -p build/
	@cd build/ && cmake -D CMAKE_BUILD_TYPE=Release ..
	@cd build/ && make install

uninstall:
	@xargs -a build/install_manifest.txt rm

# ============================================================================ #
#  DOCUMENTATION
# ============================================================================ #
docs:
	@mkdir -p build/
	@cd build/ && cmake ..

	@cd build/ && $(MAKE) anatree_docs

# ============================================================================ #
#  UNIT TESTS
# ============================================================================ #
O2_FLAGS = "-g -O2"

tests:
	@mkdir -p build/
	@cd build/ && cmake -D CMAKE_BUILD_TYPE=Debug \
                      -D CMAKE_C_FLAGS=$(O2_FLAGS) \
                      -D CMAKE_CXX_FLAGS=$(O2_FLAGS) \
								..

	@cd build/ && make anatree_test

	@build/tests/anatree_test --reporter=info --colorizer=light
	@cmake -P tests/install.cmake

# ============================================================================ #
#  LCOV COVERAGE REPORT
# ============================================================================ #
COV_C_FLAGS = "-g -O0 -Wall -fprofile-arcs -ftest-coverage"
COV_EXE_LINKER_FLAGS = "-fprofile-arcs -ftest-coverage"

coverage:
	@mkdir -p build/
	@cd build/ && cmake -D CMAKE_BUILD_TYPE=Debug \
                      -D CMAKE_C_FLAGS=$(COV_C_FLAGS) \
                      -D CMAKE_CXX_FLAGS=$(COV_C_FLAGS) \
                      -D CMAKE_EXE_LINKER_FLAGS=$(COV_EXE_LINKER_FLAGS) \
                ..
	@cd build/ && make $(MAKE_FLAGS) anatree_test

	@lcov --directory build/src/ --zerocounters

	@./build/tests/anatree_test || echo ""

  # create report
	@rm -rf tests/report/
	@lcov --capture --directory build/ --output-file ./coverage.info
	@lcov --ignore-errors empty --remove coverage.info --output-file coverage.info "/usr/*" "*/external/*" "*tests*"

  # print report to console
	@lcov --list coverage.info
  # print report to html file
	@genhtml coverage.info -o tests/report/
