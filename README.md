# Zebrafish VMR and AEBR Analysis

Welcome to the online repository for the **Zebrafish Visual Motor Response (VMR) and Acoustically Evoked Behavior Response (AEBR) Analysis Pipeline**. This repository provides an R-based workflow for recoding raw activity data and analyzing behavioral responses of zebrafish larvae recorded with **ZebraLab** (ViewPoint Life Sciences). The VMR assay evaluates visual function through light-induced changes in locomotor activity, whereas the AEBR assay provides a vision-independent control for general motor function and startle behavior. The current repository includes the VMR analysis script; the AEBR protocol and analysis approach are documented below.

The pipeline is under ongoing development and may be updated to accommodate different research projects and publications. Its development is informed by the pioneering work of researchers in the VMR and AEBR fields. Please see the References section at the end of this document for further details.

## AEBR Analysis

The AEBR assay is used alongside the VMR assay to distinguish visual dysfunction from general motor or developmental deficits. In the combined VMR/AEBR protocol, zebrafish larvae at 5 days post-fertilization (dpf) are tested individually in a 96-well plate using the ZebraLab system. For AEBR testing, larvae are adapted for 10 minutes under normal light illumination and then presented with three consecutive vibrational stimuli (200 Hz for 500 ms) at 5-minute intervals. Motor activity is recorded with the same ZebraLab imaging system used for VMR and is summarized from the raw activity data using the same activity-summarization framework. Mean activity at the onset of acoustic stimulation is compared between experimental groups and controls using Tukey's honestly significant difference (HSD) test. This provides a vision-independent measure of acoustically evoked startle behavior and general locomotor function.

## Publications Using This Pipeline

The following publications have utilized this pipeline for their research, demonstrating its application and utility in the field:

1. **ATXN2 loss of function results in glaucoma-related features supporting a role for Ataxin-2 in primary open-angle glaucoma (POAG) pathogenesis.** Shi Song Rong; Anna Larson; Janey L. Wiggs; NEIGHBORHOOD Consortium. *Vision Research*. 2025 Jan;226:108508. DOI: [10.1016/j.visres.2024.108508](https://doi.org/10.1016/j.visres.2024.108508). PMID: 39488861.
2. **A hidden structural variation in a known IRD gene: a cautionary tale of two new disease candidate genes.** Scott HA, Larson A, Rong SS, Mehrotra S, Butcher R, Chao KR, Wiggs JL, Place EM, Pierce EA, Bujakowska KM. *Cold Spring Harbor Molecular Case Studies*. 2022 Mar 24;8(2):a006131. DOI: [10.1101/mcs.a006131](https://doi.org/10.1101/mcs.a006131). PMID: 34728537.
3. **A zebrafish model system for studying the ANGPT/TIE2 pathway and glaucoma.** Shi Song Rong; Anna Larson; Janey L Wiggs. *Investigative Ophthalmology & Visual Science*. June 2022, Vol.63, 1130.
4. **Rare ATXN2 Variants in Cases with Primary Open Angle Glaucoma Cause Visual Impairment in Zebrafish.** Shi Song Rong; Anna Larson; John Simmons Borchert; Janey L Wiggs. *Investigative Ophthalmology & Visual Science*. July 2019, Vol.60, 2833.
5. **Functional annotation of glaucoma-associated ATXN2 variants using zebrafish.** Shi Song Rong; Louis R. Pasquale; Anna Larson; Kinga Maria Bujakowska; Janey L Wiggs. *Investigative Ophthalmology & Visual Science*. July 2018, Vol.59, 5157.

## References

To further explore the background and methodology behind the VMR and AEBR assays, please consult the following key references:

1. Emran, F., Rihel, J. & Dowling, J. E. **A behavioral assay to measure responsiveness of zebrafish to changes in light intensities.** *Journal of Visualized Experiments*, (20), 923. [DOI: 10.3791/923](https://doi.org/10.3791/923) (2008).
2. Liu, Y. et al. **Statistical Analysis of Zebrafish Locomotor Response.** *PLoS ONE* **10**, e0139521. [DOI: 10.1371/journal.pone.0139521](https://doi.org/10.1371/journal.pone.0139521) (2015).
3. Zeddies, D. G. & Fay, R. R. **Development of the acoustically evoked behavioral response in zebrafish to pure tones.** *Journal of Experimental Biology* **208**, 1363-1372. [DOI: 10.1242/jeb.01534](https://doi.org/10.1242/jeb.01534) (2005).
4. Faria, M., Prats, E., Novoa-Luna, K. A., Bedrossiantz, J., Gómez-Canela, C., Gómez-Oliván, L. M. & Raldúa, D. **Development of a vibrational startle response assay for screening environmental pollutants and drugs impairing predator avoidance.** *Science of the Total Environment* **650**, 87-96. [DOI: 10.1016/j.scitotenv.2018.08.421](https://doi.org/10.1016/j.scitotenv.2018.08.421) (2019).

## Contact

For further information or inquiries, please contact:

**Shi Song Rong**  
Massachusetts Eye and Ear  
Harvard Medical School  
Mass General Brigham  
Boston, MA, USA

Email: [shisong_rong@meei.harvard.edu](mailto:shisong_rong@meei.harvard.edu)
