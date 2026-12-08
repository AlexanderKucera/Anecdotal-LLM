# Anecdotal-LLM

## Motivation ##
The motivation for the project stems from the lack of available data for researchers studying illicit markets. Building from the concept of mosaic theory, by linking separate, seemingly immaterial pieces of information, one can create a larger and more valuable picture. 

The project listed here is specifically focused on identifying cities connected through the cocaine trade in Europe. While this scope is limited, I believe the steps here are generalizable for developing "anecdotal" evidence by scrapping a wide range of sources. 

I make no claims on being an expert at using LLMs for research, but I believe the below process is a fairly intuitive step-by-step guide to what I use. I will be as clear as possible about the steps and my motivation for proceeding this way. This is meant as an open source tool for other researchers so please take this an improve on the process. If you find steps that can be improved please let me know. 

Eligible documents to be used in the process include anything discussing official events in the drug trade. Most often researchers rely on data from international organizations such as the UNODC or Europol, which aggregate information and release documents to the public highlighting this information. However the connections are not always as detailed as one would hope, and the source material is often not sharable with researchers. In order to develop original, publicly available source material I cast a wider net by allowing the same official documents from international organizations, but also allowing news reports, blog posts, press releases, and other document types. 

## Programs used
1. RStudio
2. BraveSearch API
3. Ollama
4. qwen2.5vl:3B

## Steps
1. Develop prompts for BraveSearch API. This will identify what sort of keyword combinations should be used. I used prompt augmentation to create the prompts.
2. Run BraveSearch prompt in R.(you will need a BraveSearch API key. You can create an account for free and receive $5 free in calls.)
3. Manually spot check urls from BraveSearch and deduplicate
4. Develop prompt using prompt augmentation. Be clear to specify which model you are using for the LLM scrape.
5. Run LLM scrape in R

## Steps Detailed
1. My goal for this project is to find articles that document/report connections within Europe's cocaine trafficking networks. Because of this I ensure that the prompt limits articles to European sources and uses keywords that may indicate connections such as "cocaine", "trafficking", "connection", "shipment", etc,. This process is generalizable however and, depending on your goal, can have adjusted geography or keyword selection. The main idea here is to target what type of articles should be valued for information gathering. Two large benefits here are the ability to specifically state which articles are trusted sources, such as those from UNODC or Europol. Also using GPT to create the prompt I can use similar keywords in native languages to target local news sources rather than relying only on international or english language reports. 



