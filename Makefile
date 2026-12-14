.PHONY: mesh field-%

lgcp:
	@echo "******************* Fit LGCP Model*******************"
	@Rscript R/analysis/lgcp.R
	@echo "******************* Finished LGCP fit *******************"
	
poisson:
	@echo "******************* Fit Poisson Model *******************"
	@Rscript R/analysis/poisson.R
	@echo "******************* Finished Poisson fit *******************"

field-%:
	@echo " "******************* Fit latent field for variable $ "******************* "
	@Rscript R/analysis/fields.R $*
	@echo " "******************* Finihes field estimation for $ "******************* "
	
	
# cache.R arguments
WHAT ?= 
LAG ?=	
LAG_LEN ?=
cache:
	@if [ -z "$(WHAT)" ]; then \
		echo "Error: WHAT is required"; \
		echo "Usage: make cache WHAT=<value> [LAGS=<value>] [LAG_LEN=<value>]"; \
		exit 1; \
	fi
	@Rscript R/analysis/cache.R \
		--what $(WHAT) \
		$(if $(LAGS),--lags $(LAGS),) \
		$(if $(and $(LAGS),$(LAG_LEN)),--lag-len $(LAG_LEN),)
mesh:
	@echo "***Create meshes***"
	@Rscript R/analysis/mesh.R
	@echo "***Finished mesh creation***"
