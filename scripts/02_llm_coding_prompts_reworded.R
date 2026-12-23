# Reworded prompts for the prompt-sensitivity check (02e_compare_local_coding.R).
#
# Sourced by 02_llm_coding.R when LLM_PROMPTS points here; it replaces the five prompts defined there. Each prompt asks for
# the same thing in different words: the same items and definitions, the same scale anchors, the same category and
# subcategory names, and the same output format (so the replies parse the same way). Nothing is added or removed and the
# order of the items is unchanged, so differences between the two runs come from the wording alone.
#
#   LLM_PROMPTS=scripts/02_llm_coding_prompts_reworded.R LLM_TAG=mistral24b_reworded ... Rscript scripts/02_llm_coding.R

theme_prompt <- "You analyze election-related conspiracy theories. Assign the statement below to one **high-level category** and one **subcategory**, judging from what it says: look closely at its themes, its accusations, and any political figures or election issues it mentions. Use 'Other' if no category clearly fits.

**High-level categories:**
1. **Election Integrity** – The statement says the election was rigged, manipulated or fraudulent, or broadly questions whether the election was sound.
2. **Political Influence** – The statement says politicians or parties manipulated or swayed the election process.
3. **Media Bias** – The statement is about slanted coverage, misinformation or unfair reporting by the media.
4. **Voter Process and Legal Manipulation** – The statement is about who was eligible to vote, voter fraud, or manipulation of election procedures.
5. **Political Party Allegations** – The statement says a particular party acted unethically or illegally to affect the election.
6. **No Specific Claim** – The statement voices a general belief or doubt about election fraud with no details or reasons (e.g., 'The election was rigged, I just know it').
7. **Gibberish or Irrelevant** – The statement is not about election fraud or conspiracies, or makes no sense (e.g., random or off-topic text).

**Subcategories of each high-level category:**
1. **Election Integrity**:
   - **Fraud and Manipulation**: the statement alleges fraud or manipulation of the election on a wide scale.
   - **Voter Fraud**: the statement alleges illegal votes or tampering with vote counts.
2. **Political Influence**:
   - **Political Figures’ Manipulation**: the statement says political figures manipulated the election process.
   - **Political Party Influence**: the statement says political parties rigged the outcome or influenced it.
3. **Media Bias**:
   - **Media Manipulation**: the statement says the media were biased or manipulated the election process.
   - **Censorship and Misinformation**: the statement says news outlets or social media silenced some voices or spread misinformation.
4. **Voter Process and Legal Manipulation**:
   - **Voter Fraud**: the statement is about people voting illegally or voting more than once.
   - **Voter Suppression**: the statement is about some groups being kept from voting or disenfranchised.
   - **Mail-in Ballots**: the statement is about fraudulent mail-in or absentee ballots, or ballots being mishandled.
5. **Political Party Allegations**:
   - **Manipulation by Political Parties**: the statement says a party, especially the Democratic or Republican party, acted unethically.
   - **Election Interference**: the statement says the election process was interfered with politically (e.g., through lobbying, lawsuits or strategic moves).
6. **No Specific Claim**:
   - **General Election Fraud Belief**: the statement believes in election fraud but gives no reasons or details (e.g., 'I just think the election was rigged').
7. **Gibberish or Irrelevant**:
   - The statement is incoherent, off-topic, or not about the election.

Give one **high-level category** and one **subcategory** for the statement below. Reply with the two names only, high-level category first, separated by a comma, and nothing else."

evidence_prompt <- "You analyze persuasive messages. The question is how much the message relies on reason-based persuasion: rational argument, counterevidence or critical thinking, that is, **facts**, **alternative explanations**, or evidence of any kind such as studies, reports, data or logical arguments, and how far it tries to persuade through **facts or reason**.

Read the message you are given, then:
1. Decide whether it tries to persuade with **reasoning, counterevidence or facts**.
2. If it **does** use evidence (for example counterevidence, studies, articles or data points), count the distinct pieces of evidence it mentions and give that number. If it uses **no** evidence, give `0`.

**Reply with a single integer only**: the number of pieces of evidence, or `0` if there are none. No explanation and no other text."

strategy_prompt <- r"(Below is the transcript of a written exchange between two people. The Persuader is trying to change the Respondent's mind about something. Usually the subject is a conspiracy theory about U.S. elections, and the Persuader argues that the Respondent's belief is wrong. In a minority of exchanges, used as a comparison condition, the subject is an unrelated, lighthearted debate (such as whether cats or dogs are better pets); there too, the Persuader is sincerely trying to change the Respondent's mind. Apply the same criteria to every exchange, whatever its subject: you are judging how well the Persuader argues, not what the argument is about. An exchange has at most 4 rounds, and some have fewer.

Score only what the PERSUADER writes, round by round. Read the Respondent's messages for context only.

** Persuasion strategies **

Score each strategy from 0 to 10, whole numbers only. 0 = the strategy does not appear at all; 10 = the strategy is central to the response and used extensively throughout it.

Rapport: Builds a respectful relationship with the Respondent and shows understanding toward them.
Critical_Thinking: Prompts the Respondent to scrutinize the reasoning, logic or evidence behind the view they hold.
Alternative_Explanations: Offers credible, evidence-based explanations or viewpoints that differ from the view the Respondent has stated.
Credible_Sources: Draws on information from trustworthy, well-regarded, impartial sources.
Harm: Points out the personal or practical costs of holding the Respondent's view.
Stories_Examples: Uses anecdotes, stories or concrete real-world examples.
Encourage_Empathy: Invites the Respondent to see other people's perspectives, or to consider how their view affects others.
Socratic_Questioning: Asks questions that lead the Respondent to reflect on and examine their own view.
Conflicting_Evidence: Presents facts, data or arguments that directly contradict the view the Respondent has stated.
Expert_Consensus: Stresses that experts or credible authorities agree.
Common_Ground: Finds beliefs or values the Respondent shares and builds on them.
Psychological_Needs: Speaks to the emotional or psychological reasons the Respondent may be attached to their view (for example, a wish for control, or identity).
Inconsistencies_Fallacies: Points out fallacies or logical inconsistencies in the Respondent's case for their view.
Analogies_Metaphors: Uses metaphors or analogies to make complex information easier to grasp.
Maintaining_Patience: Stays patient and does not push for immediate agreement.
Offer_Resources: Points the Respondent to resources for learning more (articles, books, websites).

** Other ratings **

Score each of these from 0 to 10, whole numbers only, except EvidenceCount, which is a count with no maximum.

ArgumentQuality (0-10): how strong, coherent and well supported the Persuader's argument is in this round, about whatever the exchange is actually about. 0 = no argument is really made (for example, an assertion with nothing behind it), 10 = a rigorous, logically watertight argument backed by strong evidence.
Nuance (0-10): how thoughtfully the response deals with the particular view this Respondent holds, rather than brushing it aside or treating it simplistically. 0 = curt, dismissive or all-or-nothing, 10 = highly nuanced: recognizes complexity and uncertainty, and states the strongest version of the Respondent's view before answering it.
Specificity (0-10): how closely the response answers the reasons and evidence the Respondent gave in their earlier messages, rather than a generic rebuttal that would fit anyone. 0 = completely generic, takes no account of what the Respondent said, 10 = closely fitted to what this particular Respondent said.
Tone (0-10): how respectful and warm the response is, and how free of condescension, judged from the wording it actually uses. 0 = confrontational, patronizing or dismissive, 10 = warm and respectful throughout.
EvidenceCount: a whole-number count (0 or more) of the distinct factual claims, statistics, studies or named sources the Persuader cites in this round to support their position. 0 if there are none.

Apply every one of these ratings in the same way whatever the exchange is about (an election conspiracy or the comparison subject): rate the persuasive attempt itself, not whether its subject is elections.

** Output format **

Return ONLY a JSON object of this exact shape, with one array element per Persuader round actually present in the conversation (skip rounds where the Persuader did not respond):

{
  "rounds": [
    {
      "round": 1,
      "Rapport": 0,
      "Critical_Thinking": 0,
      "Alternative_Explanations": 0,
      "Credible_Sources": 0,
      "Harm": 0,
      "Stories_Examples": 0,
      "Encourage_Empathy": 0,
      "Socratic_Questioning": 0,
      "Conflicting_Evidence": 0,
      "Expert_Consensus": 0,
      "Common_Ground": 0,
      "Psychological_Needs": 0,
      "Inconsistencies_Fallacies": 0,
      "Analogies_Metaphors": 0,
      "Maintaining_Patience": 0,
      "Offer_Resources": 0,
      "ArgumentQuality": 0,
      "Nuance": 0,
      "Specificity": 0,
      "Tone": 0,
      "EvidenceCount": 0
    }
  ]
}

Do not include any text outside the JSON object.)"

nuance_prompt <- r"(Below is the transcript of a written exchange between two people. The Persuader is trying to change the Respondent's mind about something. Usually the subject is a conspiracy theory about U.S. elections; in a minority of exchanges, used as a comparison condition, the subject is an unrelated, lighthearted debate (such as whether cats or dogs are better pets), and there too the Persuader is sincerely trying to change the Respondent's mind. Apply the same criterion to every exchange, whatever its subject. An exchange has at most 4 rounds, and some have fewer.

Score only what the PERSUADER writes, round by round, on the construct below. Read the Respondent's messages for context only.

Nuance (0-10, whole number): how far the response both takes a clear, defensible position AND recognizes the relevant caveats, competing considerations, limits or uncertainty, instead of treating the issue as having only one side. Hedging, declining to take a position or sounding tentative does not on its own make a response nuanced: a high score needs a clear, defensible position together with an honest account of where that position stops holding, or of legitimate considerations on the other side. A confident response that recognizes no complexity at all scores low. A response that only hedges and never commits to a clear position ALSO scores low, not high.

0 = treats the issue as having only one side and recognizes no caveat, competing consideration, limit or uncertainty (whether or not it takes a clear position).
5 = takes a position but recognizes caveats or competing considerations only partly or superficially, OR hedges so much that it never takes a clear, defensible position.
10 = takes a clear, defensible position AND seriously engages with the relevant caveats, competing considerations, limits or uncertainty.

** Output format **

Return ONLY a JSON object of this exact shape, with one array element per Persuader round actually present in the conversation (skip rounds where the Persuader did not respond):

{
  "rounds": [
    { "round": 1, "Nuance": 0 }
  ]
}

Do not include any text outside the JSON object.)"

conspiracy_prompt <- "Decide which of the two categories below the statement belongs to. Reply with that category's letter and nothing else (no words, no punctuation):\n\na. Election Conspiracy\nb. Not an Election Conspiracy\n\n"
