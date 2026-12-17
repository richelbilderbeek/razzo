# razzo

Branch    |[![Travis CI logo](https://raw.githubusercontent.com/richelbilderbeek/razzo/master/pics/TravisCI.png)](https://travis-ci.org)                                                                    |[![AppVeyor logo](https://raw.githubusercontent.com/richelbilderbeek/razzo/master/pics/AppVeyor.png)](https://www.appveyor.com)                                                                                                                 |[![Codecov logo](https://raw.githubusercontent.com/richelbilderbeek/razzo/master/pics/Codecov.png)](https://www.codecov.io)
----------|---------------------------------------------------------------------------------------------------------------------------------|--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|----------------------------------------------------------------------------------------------------------------------------------------------------------------
`master`  |[![Build Status](https://travis-ci.org/richelbilderbeek/razzo.svg?branch=master)](https://travis-ci.org/richelbilderbeek/razzo)  |[![Build status](https://ci.appveyor.com/api/projects/status/4xlom8k9uspme1i2/branch/master?svg=true)](https://ci.appveyor.com/project/richelbilderbeek/razzo/branch/master)    |[![codecov.io](https://codecov.io/github/richelbilderbeek/razzo/coverage.svg?branch=master)](https://codecov.io/github/richelbilderbeek/razzo?branch=master)
`develop` |[![Build Status](https://travis-ci.org/richelbilderbeek/razzo.svg?branch=develop)](https://travis-ci.org/richelbilderbeek/razzo) |[![Build status](https://ci.appveyor.com/api/projects/status/4xlom8k9uspme1i2/branch/develop?svg=true)](https://ci.appveyor.com/project/richelbilderbeek/razzo/branch/develop)  |[![codecov.io](https://codecov.io/github/richelbilderbeek/razzo/coverage.svg?branch=develop)](https://codecov.io/github/richelbilderbeek/razzo?branch=develop)
`giovanni`|[![Build Status](https://travis-ci.org/richelbilderbeek/razzo.svg?branch=giovanni)](https://travis-ci.org/richelbilderbeek/razzo)|[![Build status](https://ci.appveyor.com/api/projects/status/4xlom8k9uspme1i2/branch/giovanni?svg=true)](https://ci.appveyor.com/project/richelbilderbeek/razzo/branch/giovanni)|[![codecov.io](https://codecov.io/github/richelbilderbeek/razzo/coverage.svg?branch=giovanni)](https://codecov.io/github/richelbilderbeek/razzo?branch=giovanni)
`richel`  |[![Build Status](https://travis-ci.org/richelbilderbeek/razzo.svg?branch=richel)](https://travis-ci.org/richelbilderbeek/razzo)  |[![Build status](https://ci.appveyor.com/api/projects/status/4xlom8k9uspme1i2/branch/richel?svg=true)](https://ci.appveyor.com/project/richelbilderbeek/razzo/branch/richel)    |[![codecov.io](https://codecov.io/github/richelbilderbeek/razzo/coverage.svg?branch=richel)](https://codecov.io/github/richelbilderbeek/razzo?branch=richel)

Research project by Giovanni Laudanno and Richel J.C. Bilderbeek.

![](https://raw.githubusercontent.com/richelbilderbeek/razzo/master/pics/razzo_logo_2.png)

Primary tasks:

 * Giovanni Laudanno: making each step right
 * Richel J.C. Bilderbeek: big picture, software architecture, testing, continuous integration

The research project uses these GitHub repo's:

 * [razzo](https://github.com/richelbilderbeek/razzo): R code
 * [raztr](https://github.com/richelbilderbeek/raztr): `razzo` results of a test run
 * [razzo_project](https://github.com/richelbilderbeek/razzo_project): bash scripts to run and analyse an experiment
 * [razzo_article](https://github.com/richelbilderbeek/razzo_article): scientific manuscript (private GitHub for now)
 * [razzo_pilot_results](https://github.com/richelbilderbeek/razzo_pilot_results): results of the pilot runs

## Roadmap

### Project stages

 * `Ignition`: prepare to do the experiment badly, e.g. short MCMC chains, few replicates, etc.
 * `Launch`: prepare to do the experiment correctly, in line with manuscript
 * `Flight`: running the experiment, maintaining the process
 * `Land`: write down results

## Function overview

See [doc](https://github.com/richelbilderbeek/razzo/blob/master/doc/README.md).

## Installation

See [doc/install.md](https://github.com/richelbilderbeek/razzo/blob/master/doc/install.md).

## Package dependencies

Package                                         |[![Travis CI logo](https://raw.githubusercontent.com/richelbilderbeek/razzo/master/pics/TravisCI.png)](https://travis-ci.org)                                                        |[![Codecov logo](https://raw.githubusercontent.com/richelbilderbeek/razzo/master/pics/Codecov.png)](https://www.codecov.io)
------------------------------------------------|---------------------------------------------------------------------------------------------------------------------|--------------------------------------------------------------------------------------------------------------------------------------------------
[babette](https://github.com/ropensci/babette)  |[![Build Status](https://travis-ci.org/ropensci/babette.svg?branch=master)](https://travis-ci.org/ropensci/babette)  |[![codecov.io](https://codecov.io/github/ropensci/babette/coverage.svg?branch=master)](https://codecov.io/github/ropensci/babette/branch/master)
[beautier](https://github.com/ropensci/beautier)|[![Build Status](https://travis-ci.org/ropensci/beautier.svg?branch=master)](https://travis-ci.org/ropensci/beautier)|[![codecov.io](https://codecov.io/github/ropensci/beautier/coverage.svg?branch=master)](https://codecov.io/github/ropensci/beautier/branch/master)
[beastier](https://github.com/ropensci/beastier)|[![Build Status](https://travis-ci.org/ropensci/beastier.svg?branch=master)](https://travis-ci.org/ropensci/beastier)|[![codecov.io](https://codecov.io/github/ropensci/beastier/coverage.svg?branch=master)](https://codecov.io/github/ropensci/beastier/branch/master)
[mauricer](https://github.com/ropensci/mauricer)|[![Build Status](https://travis-ci.org/ropensci/mauricer.svg?branch=master)](https://travis-ci.org/ropensci/mauricer)|[![codecov.io](https://codecov.io/github/ropensci/mauricer/coverage.svg?branch=master)](https://codecov.io/github/ropensci/mauricer/branch/master)
[mbd](https://github.com/Giappo/mbd)            |[![Build Status](https://travis-ci.org/Giappo/mbd.svg?branch=master)](https://travis-ci.org/Giappo/mbd)              |[![codecov.io](https://codecov.io/github/Giappo/mbd/coverage.svg?branch=master)](https://codecov.io/github/Giappo/mbd/branch/master)
[tracerer](https://github.com/ropensci/tracerer)|[![Build Status](https://travis-ci.org/ropensci/tracerer.svg?branch=master)](https://travis-ci.org/ropensci/tracerer)|[![codecov.io](https://codecov.io/github/ropensci/tracerer/coverage.svg?branch=master)](https://codecov.io/github/ropensci/tracerer/branch/master)

## Data

Data                  |DOI
----------------------|----------------------------------------------------------------------------------------------------------------
razzo v1.0            |[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.3970327.svg)](https://doi.org/10.5281/zenodo.3970327)
razzo_article v1.0    |[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.3969899.svg)](https://doi.org/10.5281/zenodo.3969899)
razzo_project         |[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.3969932.svg)](https://doi.org/10.5281/zenodo.3969932)

## Image attribution

From https://commons.wikimedia.org/wiki/File:RocketX.png

Image comes from Template:Http://wpclipart.com which ONLY features public domain images and provides extensive source information on their &quot;Legal&quot; page: Template:Http://www.wpclipart.com/legal.html [Public domain]



## Source code

The source code is at [https://github.com/richelbilderbeek/razzo](https://github.com/richelbilderbeek/razzo).
