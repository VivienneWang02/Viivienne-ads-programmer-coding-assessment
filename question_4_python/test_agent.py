"""Offline unit test with explicitly mocked structured LLM responses."""
import unittest
import pandas as pd
from clinical_agent import ClinicalTrialDataAgent

class MockModel:
    def __init__(self, responses):
        self.responses = iter(responses)
    def invoke(self, prompt):
        assert 'Schema:' in prompt and 'Question:' in prompt
        return next(self.responses)

class AgentTest(unittest.TestCase):
    def test_three_queries(self):
        ae = pd.DataFrame({'USUBJID':['01','01','02','03'], 'AESEV':['MODERATE','MODERATE','MILD',None], 'AETERM':['HEADACHE','HEADACHE','RASH','OTHER'], 'AESOC':['NERVOUS SYSTEM DISORDERS','NERVOUS SYSTEM DISORDERS','SKIN DISORDERS','CARDIAC DISORDERS']})
        responses = [{'target_column':'AESEV','filter_value':'MODERATE'}, {'target_column':'AETERM','filter_value':'HEADACHE'}, {'target_column':'AESOC','filter_value':'CARDIAC'}]
        agent = ClinicalTrialDataAgent(ae, MockModel(responses))
        for question, expected in [('Who had moderate severity?', ['01']),('Who had headache?', ['01']),('Who had cardiac events?', ['03'])]:
            result = agent.ask(question)
            print(question, result)
            self.assertEqual(result['subject_ids'], expected)
            self.assertEqual(result['subject_count'], len(expected))
        with self.assertRaises(ValueError):
            agent.execute({'target_column':'USUBJID','filter_value':'01'})

if __name__ == '__main__':
    unittest.main()
