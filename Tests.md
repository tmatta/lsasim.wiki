We verified the functions in lsasim package (version 1.0.1) and took into considertayion the following factors: sample size, test length, number of booklets, item parameters, and population distributions.

Three open-source R software package TAM (version 2.4-9), mirt (version 1.25), and ltm version (1.0-0) were chosen for IRT calibration. Default settings such as the estimation method, which is marginal maximum likelihood was used in TAM and ltm, and unconditional maximum likelihood factor analysis model in ltm, via the Expectation-Maximization (EM) algorithm approach, were used.

We tested the following conditions:

1. Item parameter recovery: unrotated booklet design

    * [One booklet, single format: 1PL items](https://github.com/tmatta/lsasim/wiki/One-booklet-1PL-items)
    * [One booklet, single format: 2PL items](https://github.com/tmatta/lsasim/wiki/One-booklet-2PL-items)
    * [One booklet, single format: 3PL items](https://github.com/tmatta/lsasim/wiki/One-booklet-3PL-items)
    * [One booklet, single format: PC items](https://github.com/tmatta/lsasim/wiki/One-booklet-PC-items)
    * [One booklet, single format: GPC items](https://github.com/tmatta/lsasim/wiki/One-booklet-GPC-items)
    * [One booklet, mixed formats: 1PL and PC items](https://github.com/tmatta/lsasim/wiki/One-booklet-1PL-and-PC-items)
    * [One booklet, mixed formats: 2PL and GPC items](https://github.com/tmatta/lsasim/wiki/One-booklet-2PL-and-GPC-items)

2. Item parameter recovery: rotated booklet design

    * [Multiple booklets, single format: 1PL items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-1PL-items)
    * [Multiple booklets, single format: 2PL items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-2PL-items)
    * [Multiple booklets, single format: 3PL items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-3PL-items)
    * [Multiple booklets, single format: PC items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-PC-items)
    * [Multiple booklets, single format: GPC items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-GPC-items)
    * [Multiple booklets, mixed formats: 1PL and PC items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-1PL-and-PC-items)
    * [Multiple booklets, mixed formats: 2PL and GPC items](https://github.com/tmatta/lsasim/wiki/Multiple-booklets-2PL-and-GPC-items)
    * [PISA 2012 mathematics items](https://github.com/tmatta/lsasim/wiki/PISA-2012-mathematics-itemss)

3. Latent trait recovery: group differences

    * [Unrotated booklet design, Rasch model with latent regressors](https://github.com/tmatta/lsasim/wiki/Unrotated-booklet-design-Rasch-model-with-latent-regressors)
    * [Rotated booklet design, Rasch model with latent regressors](https://github.com/tmatta/lsasim/wiki/Rotated-booklet-design-Rasch-model-with-latent-regressors)
    * [PISA 2012 design, background questions (ST88) as latent regressors](https://github.com/tmatta/lsasim/wiki/PISA-2012-design-background-questions-(ST88)-as-latent-regressors)
    * [PISA 2012 design, background questions (ST89) as latent regressors](https://github.com/tmatta/lsasim/wiki/PISA-2012-design-background-questions-(ST89)-as-latent-regressors)
    * [Two groups’ distributions recovery](https://github.com/tmatta/lsasim/wiki/Two-groups-distributions-recovery)
    * [Nine groups’ distributions recovery](https://github.com/tmatta/lsasim/wiki/Nine-groups-distributions-recovery)

The current development version of lsasim (> 2.0.0) is currently going through a testing phase regarding the calculation of sampling weights. A tutorial for helping with the testing is available in the link below; all contributions are welcome.

- [Testing sampling weights on lsasim
](https://github.com/tmatta/lsasim/wiki/Testing-sampling-weights-on-lsasim)