General approach for code repository
==============================================

This repository contains all source code and scripts that make up the diagnostic tools developed at the Canadian Centre for Climate Modelling and Analysis (CCCma).  The repository has been initially populated using installed source and scripts code as of 1 February 2017.  

VERY IMPORTANT NOTE : The change history before 1 February 2017 was maintained using RCS.  These programs, and their histories, will continue to be available at CCCma.  If you need to access these files please contact Fouad Majaess at Fouad.Majaess@canada.ca.

NOTE 1:  Data files should not be included in git, especially binary files, since they bloat the repository making it difficult to use efficiently.  These files need to maintained outside of git with the exact approach to be discussed.

NOTE 2: For the compilation it is required that the directory structure NOT be changed, i.e., everything should exist under current directory structure.

NOTE 3: Diagnostics for the AGCM and any overlapping routines are held in this respository.  To use CanAM one must also pull down this respository.

Git specific information
=============================================

The branching structure to maintain this group of codes is suggested as follows.

1. The "master" branch will contain all codes that are deemed good enough for use in projects.  This will be frozen and tagged periodically.
2. The "develop" branch will be the starting point for developments (new or updates).
3. Appropriately names branches will be made from "develop" as needed to modify or add new codes.  It is suggested we use meaningful branch names to make it easier to identify them.

The "master" and "develop" branch will only be touched by the project maintainer who will periodically merge and "freeze" the codes.  Each freeze of the codes will be provided an unique tag, e.g., diag_v1.0, which will allow us to more easily identify and extract the codes in the future.

NOTE: No one other than the project maintainer is allowed to modify the master or develop branch or should create new branches directly from it.

After each freeze of the code on the master the "develop" branch will be updated and people can create new branches from "develop" for their specific application.

NOTE: No one other than the project maintainer should merge their branches back onto the "develop" branch.  Instead they should use gitlab, or if it is broken an email, to send a request for a branch merge to the project maintainer. They will first test the new, or updated, conversion code and if it passes perform the merge.