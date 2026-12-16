# Beamer-Presentation-NOAA-logo
Rmd template for creating a Beamer Presentation with NOAA logo and colors
Author: Liz Brooks
Date Created: 16 October 2024

Beamer presentations are waaaay better than powerpoint.  
This beamer code will produce a pdf with "table of contents" bullets across the top, one bullet per slide and the Section heading over each of the bullet collections.   The bullets are actually hyperlinks so that you can quickly jump from one section to another.


Contents:

/code/make_fake_figures.R - simple function to make fake plots that are pulled into the presentation 

/figures/*.png - some fake figures created with make_fake_figures.Rmd

/presentation/Presentation_code.Rmd - this is an Rmarkdown file that I update with each assessment.  This Rmd code just has simple slides explaining the different sections -- basically a skeleton that you can modify with more assessment-relevant headers like "TOR1", "TOR2", etc.

/rds - i forget what is in this file, but i included it to show how you can work with this type of file directly in the Rmd code.

/tables - this also has a fake csv file that i included to show you how you can pull in this file type and work with it directly to make your presentation.

This repository is a scientific product and is not official communication of the National Oceanic and Atmospheric Administration, or the United States Department of Commerce. All NOAA GitHub project code is provided on an ‘as is’ basis and the user assumes responsibility for its use. Any claims against the Department of Commerce or Department of Commerce bureaus stemming from the use of this GitHub project will be governed by all applicable Federal law. Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by the Department of Commerce. The Department of Commerce seal and logo, or the seal and logo of a DOC bureau, shall not be used in any manner to imply endorsement of any commercial product or activity by DOC or the United States Government.