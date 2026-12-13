from pathlib import Path
import pandas as pd
from clinical_agent import ClinicalTrialDataAgent
from test_agent import MockModel
import argparse

parser = argparse.ArgumentParser()
parser.add_argument('--mock', action='store_true', help='Use predetermined responses for these three examples only')
args = parser.parse_args()
ae = pd.read_csv(Path(__file__).with_name('adae.csv'))
queries = ['Give me subjects with moderate severity AEs.', 'Who reported headache?', 'Which subjects had cardiac events?']
responses = [{'target_column':'AESEV','filter_value':'MODERATE'}, {'target_column':'AETERM','filter_value':'HEADACHE'}, {'target_column':'AESOC','filter_value':'CARDIAC'}]
agent = ClinicalTrialDataAgent(ae, MockModel(responses) if args.mock else None)
for question in queries:
    print(question, agent.ask(question))
