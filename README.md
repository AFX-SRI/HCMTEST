PeopleSoft HCM – Production Source Code
Purpose:
This repository maintains the PeopleSoft HCM SQR and COBOL source code for the Production environment.

Repository Structure:

ps_app_home/ – Application source files (SQR and COBOL).
ps_cust_home/ – Customized source files (SQR and COBOL).

Branching Strategy
prod – Production source code baseline and default branch.
staging – Code changes intended for Production migration.

Change Management
All code changes must be uploaded to the staging branch and merged into the prod branch through approved Pull Requests. Direct pushes to the prod branch are restricted once branch protection is enabled.
