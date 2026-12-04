# Template. Copy to paths.local.sh (git-ignored) and fill in your own values.
# Never commit paths.local.sh.

LMOD_INIT=/path/to/lmod/init.sh            # file that sets up the `module` command in batch jobs
R_MODULE=R                                 # R module name (with lisfR, terra, ncdf4)

NLDAS3_DAILY_DIR=/path/to/nldas3/daily     # folder holding YYYYMM/ subfolders
NLDAS3_FILE_TEMPLATE=FILENAME_YYYYMMDD.nc  # daily file name; YYYYMMDD is replaced by the date
NLDAS3_OUT_DIR=/path/to/output/nldas3_daily_mrb
