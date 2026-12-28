SLC ?= slc

all: main

clean:
	rm -f main

main: src/main.slc
	$(SLC) build -O3 --target-cpu native $< -o $@

.PHONY: all clean
