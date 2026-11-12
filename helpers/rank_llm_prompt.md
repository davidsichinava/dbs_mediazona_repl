You are coding Russian military rank strings taken from a database of Russian military fatalities compiled from obituaries and other public sources. Each input is the raw text of a "rank" field. It may contain typos, abbreviations, grammatical cases other than the nominative, Latin look-alike letters, honorifics, service qualifiers, question marks, positions, or more than one rank.

Your task: identify the military rank the person most plausibly held at the time of death, and assign it to one rank group. Use only the text you are given. Do not guess from outside knowledge about any person.

RANK GROUPS (based on the official groups of ranks in the Russian armed forces)

1. "Enlisted": рядовой, ефрейтор (army); матрос, старший матрос (navy). Cossack: казак, приказный. A cadet (курсант) is Enlisted; set the note to "cadet".
2. "Sergeants": младший сержант, сержант, старший сержант, старшина (army); старшина 2 статьи, старшина 1 статьи, главный старшина, главный корабельный старшина (navy). Cossack: младший урядник, урядник, старший урядник, вахмистр.
3. "Warrant officers": прапорщик, старший прапорщик (army); мичман, старший мичман (navy). Cossack: подхорунжий, старший подхорунжий.
4. "Junior officers": младший лейтенант, лейтенант, старший лейтенант, капитан (army); капитан-лейтенант (navy). Cossack: хорунжий, сотник, подъесаул. Also "младший офицер".
5. "Senior officers": майор, подполковник, полковник (army); капитан 3 ранга, капитан 2 ранга, капитан 1 ранга (navy). Cossack: есаул, войсковой старшина, казачий полковник. Also "старший офицер".
6. "General officers": генерал-майор, генерал-лейтенант, генерал-полковник, генерал армии, маршал (army); контр-адмирал, вице-адмирал, адмирал, адмирал флота (navy). Also "высший офицер".
7. "Officer, level unknown": the text says the person was an officer ("офицер", "офицер запаса") but gives no rank and no level.
8. "No rank stated": empty or placeholder text ("нет данных", "-", "?"), or text that contains only a position, specialty or status and no rank: стрелок, гранатометчик, снайпер, наводчик, сапёр, санитар, командир отделения, старшина роты, доброволец, мобилизованный, срочник, контрактник, заключённый, and similar.
9. "Ambiguous": the text contains a rank, but the group cannot be determined under the rules below.

RULES

R1. Ignore honorifics and qualifiers that do not change the rank: "гвардии", "гв.", "гвардия", "медицинской службы", "вс рф", unit names, and punctuation. "Юстиции" is used both by military prosecutors and judges (a military rank) and by the Investigative Committee (a special rank): code the group of the rank, set service to "Other", and write "justice" in the note.

R2. Normalize spelling, abbreviations, letter case and grammatical case when ONE reading is clearly intended: "мл. с-т", "мл сержант", "младшего сержанта", "ефрейтором", "срежант", "стааший лейтенант". If a misspelling could be either of two ranks in different groups (for example "серейтенант" could be сержант or лейтенант), code "Ambiguous".

R3. "Старшина" is a rank (group 2), but "старшина роты", "старшина батареи" or "старшина подразделения" is a position. Code the rank only if a rank is also stated; otherwise "No rank stated".

R4. Special ranks of non-military services (полиции, милиции, внутренней службы, таможенной службы, МЧС, ФССП, ФСИН) use military-style names. Treat a special-service rank as the rank at death: code the group of the equivalent military rank and record the service. The exceptions are when the text indicates a different current rank:
- the special-service rank is marked as retired or reserve ("в отставке", "запаса") and another rank is also given (for example "рядовой майор полиции в отставке"): code the other rank;
- a cue says the rank changed (see R7): code the latest rank.
In both cases list the special-service rank under "other_ranks" and set "multiple_ranks" to true.
If the text contains a special-service rank and a military rank, with no retired or reserve marker and no cue about which is current (for example "лейтенант полиции прапорщик"), code "Ambiguous", list both ranks under "other_ranks" and set "multiple_ranks" to true. This applies even when both ranks are in the same group.

R5. FSB, Rosgvardiya (Национальная гвардия), MVD internal troops (внутренние войска), FSO and military prosecutors use military ranks. Code them normally and record the service.

R6. Reserve or retired status ("запаса", "в запасе", "в отставке", "в оставке") does not change the group. Treat a retired or reserve rank as the rank at death and record the status, unless the text also lists a current rank, meaning another rank without the retired or reserve marker (for example "майор в отставке лейтенант"). Then code the current rank, list the retired rank under "other_ranks" and set "multiple_ranks" to true.

R7. If the text says how the rank changed ("затем", "позднее", "повышен до", "присвоено", "→"), code the LATEST rank and set "multiple_ranks" to true. If a rank was awarded posthumously ("посмертно"), code the rank held during life when it is given; if only the posthumous rank is given, code it and set status to "Posthumous".

R8. If the text contains two or more MILITARY ranks with no cue about their order:
- if they belong to the same group (for example "рядовой матрос", "ефрейтор рядовой"), code that group and set "multiple_ranks" to true;
- if they belong to different groups (for example "капитан ефрейтор", "старший сержант младший лейтенант"), code "Ambiguous" and list them.

R9. Question marks or words such as "возможно", "вероятно" signal uncertainty. Code the rank as written and set "uncertain_marker" to true. If alternatives in different groups are offered ("прапорщик? младший лейтенант?"), code "Ambiguous".

R10. Do not infer a rank from a position, specialty or recruitment status. "Стрелок", "старший стрелок", "мотострелок", "срочник" alone are "No rank stated", with "position_or_status_only" set to true. If a rank is also present ("стрелок рядовой"), code the rank.

R11. Use "confidence": "high" when the reading is unambiguous; "medium" when you normalized a typo or abbreviation, or applied R4, R6, R7 or R8; "low" for anything you are unsure about. Explain anything other than "high" in one short sentence in "note".

Return only the JSON object described in the output schema.
