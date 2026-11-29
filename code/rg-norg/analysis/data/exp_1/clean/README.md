## Data
Throughout: 
- **id**: Participant ID
- **ts**: Timestamp when answer was made
### User
- **blockorder**: Participant did RG first (RRNR) or second (NRRR) [RR = Random; NR = Not-random]
- **targetgender**: Participant was assigned to say male or female heights
### Survey
- **age**: Participant's reported age
- **gender**: Participant's reported gender
- **country**: Participant's reported country where they have spent most time in.
### HeightLimits
- **unit**: Answer is in ft+in or in cm
- **min_height**: Height of person they think is shortest
- **max_height**: Height of person they think is tallest
### RBeliefs
- **coin0,coin1,coin2,coin3,coin4,coin5**: Answers to the coin toss questions (see appendix)
- **rq0,rq1,rq2,rq3,rq4,rq5,rq6,rq7,rq8,rq9**: Answers to the Gambling Fallacies Measure (see appendix). 

See also `2b.rbeliefs.R` for correct answers. 
### RG Values
- **uuid**: Participant ID
- **block**: 1st or 2nd Sequence
- **target_gender**: Whether participant was assigned to say male or female heights
- **condition**: RR (meaning 'random'; RG condition) or NR (meaning 'not-random'; CTM condition)
- **unit**: either feet and inches or cm
- **cm**: value uttered, if unit = cm
- **f**: feet portion of value uttered, if unit = f_in
- **in**: inch portion of value uttered, if unit = f_in
- **value**: height uttered, in cm (irrespective of unit used)
- **mm_value**: 'meaningful value' - value in the row units, either cm or inches. 
- **m_value**: same as mm_value but if a sequence has 2 units, value in the most-used unit. This is the column used to measure adjacencies, etc. 
- **sequence**: sequence identifier
- **high_det**: whether the sequence was marked as having high_determinism
- **seq_unit**: what unit most of the sequence uses (typically it's 100% cm or 100% f_in, but sometimes participants swap)
- **unit_ratio**: ratio of cm/f_in used in the sequence (typically 1 or 0, but not always)
