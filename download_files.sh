# Set a proper browser User-Agent variable
UA="Mozilla/5.0"

# Respondent Data
mkdir -p Data/Respondent
wget --user-agent="$UA" https://www.bls.gov/tus/datafiles/atusresp-0324.zip && \
unzip -q atusresp-0324.zip -d Data/Respondent/ && \
rm atusresp-0324.zip

# Roster Data
mkdir -p Data/Roster
wget --user-agent="$UA" https://www.bls.gov/tus/datafiles/atusrost-0324.zip && \
unzip -q atusrost-0324.zip -d Data/Roster/ && \
rm atusrost-0324.zip

# Activity Data
mkdir -p Data/Activity
wget --user-agent="$UA" https://www.bls.gov/tus/datafiles/atusact-0324.zip && \
unzip -q atusact-0324.zip -d Data/Activity/ && \
rm atusact-0324.zip

# CPS Data
mkdir -p Data/CPS
wget --user-agent="$UA" https://www.bls.gov/tus/datafiles/atuscps-0324.zip && \
unzip -q atuscps-0324.zip -d Data/CPS/ && \
rm atuscps-0324.zip