import pandas as pd
from bertopic import BERTopic
from sentence_transformers import SentenceTransformer

# 1. Load the SLA-filtered dataset
df = pd.read_csv("../data/boston_clean.csv") 
df = df.dropna(subset=['closure_reason'])
docs = df['closure_reason'].tolist()

# 2. Initialize the Embedding Model on Apple Silicon GPU
embedding_model = SentenceTransformer("all-MiniLM-L6-v2", device="mps")

# 3. Fit BERTopic to discover operational clusters (minimum 50 tickets per topic)
topic_model = BERTopic(
    embedding_model=embedding_model,
    min_topic_size=50, 
    calculate_probabilities=False
)
topics, probs = topic_model.fit_transform(docs)

# 4. Merge the AI-generated Topic Names back to the dataset
df['topic_id'] = topics
topic_info = topic_model.get_topic_info()
df = df.merge(topic_info[['Topic', 'Name']], left_on='topic_id', right_on='Topic', how='left')
df = df.rename(columns={'Name': 'ai_topic_name'})

# 5. Export for reporting
df.to_csv("../data/boston_bertopic_results.csv", index=False)
