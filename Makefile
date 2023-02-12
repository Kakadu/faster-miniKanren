.PHONY: clean counting
clean:

counting:
	$(RM) unif.scm
	ln -s unif_count.scm unif.scm

noncounting:
	$(RM) unif.scm
	ln -s unif_default.scm unif.scm
