# Study Cohort Sets

Each cohort set is store in a separate folder.

Large scale characterization and treatment initaiation analyses are based on a single MDD cohort
that is indexed on first MDD diagnosis.

The antidepressant duration and quatity analysis is based on 9 cohorts in the "initiaion_of_ad_after_mdd_dx" folder.
These cohorts were created with Capr code in the extras folder. The are indexed on first ssri, nsri, and other_ad drug after an MDD diagnois.
There are three era gaps used for sensitivity analysis: 7, 14, 21 days.
That gives us 3*3=9 cohorts.

The treatment switch and psychotics analysis are based on 9 cohorts in the initiation_of_ad_after_mdd_dx_with_surveillance_window folder.
These are almost exactly the same as the 9 cohorts in initiaion_of_ad_after_mdd_dx but they have a surveillance window added to the end of each cohort
end date. The surveillance window matches the era gap. So when we use an era gap of 7 days we also add a surveillance window of 7 days. Same for 14 and 21 day era gaps.
