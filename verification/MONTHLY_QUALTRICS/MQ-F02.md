# MQ-F02 Creation log precedes activation and publication

The public workflow documents creating, activating, and publishing the monthly survey. A recorded `CreateSurvey` also controls repeat creation and eligibility for distribution. [Creation help](../../man/qualtrics_create_monthly_survey.Rd) · [Send help](../../man/qualtrics_send_monthly_survey.Rd)

The code appends `CreateSurvey` immediately after cloning and before activation and publication. If a later request fails, the marker may suppress creation on retry while leaving the survey eligible for the send workflow. The order is confirmed from source. Failure recovery has not been exercised. [Creation workflow](../../R/Qualtrics_Monthly_CreateSurvey.R#L90) · [Send guard](../../R/Qualtrics_Monthly_SendSurvey.R#L102)

The open decision is how to record a created but unpublished survey so a repeat can complete the missing work without cloning a second survey. A focused reproducer would return a new ID from the create call, fail publication, and inspect the log and next create/send calls. [Monthly creation test](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i03-create-activate-and-publish-the-monthly-survey)
