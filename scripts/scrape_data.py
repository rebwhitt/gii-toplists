from bs4 import BeautifulSoup
import requests
import csv
import os


def scrape_tables(url, filename):
    # get and load the webpage as the variable "soup" from the above url
    response = requests.get(url, verify=False)
    soup = BeautifulSoup(response.content, 'html.parser')

    # grab number of pages in current list from the data value of the "last page" button
    num_pages = int(soup.find("a","btn--pag-last")['data-page'])

    # make empty list to hold all the data
    rows = []

    # for each page in the table
    for i in range(1, num_pages+1):
        print("Getting page",i)
        table_url = url+"?page="+str(i)

        # get and load the webpage as the variable "soup" from the above url
        response = requests.get(table_url, verify=False)
        soup = BeautifulSoup(response.content, 'html.parser')

        # find the table that holds the toplists data
        table = soup.find("table", "records-table")

        # loop through every row in the table
        for row in table.find_all("tr"):

            # save cells in the row in array called "entries"
            entries = row.find_all("td")
            if(len(entries) > 0):

                # save selected values from each row in JSON format in list called "rows"
                rows.append({
                    "Rank": entries[0].text.strip(),
                    "Mark": entries[1].text.strip(),
                    "WIND": entries[2].text.strip(),
                    "Competitor": entries[3].text.strip(),
                    "Nat": entries[5].text.strip(),
                    "Date": entries[9].text.strip(),
                    "ResultScore": entries[10].text.strip(),
                })

    # then open the file based on the filename passed in
    fields = ["Rank", "Mark", "WIND", "Competitor", "Nat", "Date", "ResultScore"]
    with open(filename, 'w', newline='', encoding="utf-8") as file:
        writer = csv.DictWriter(file, fieldnames=fields)
        writer.writeheader()

        # and write each row of data into the file
        for item in rows:
            writer.writerow(item)

    print(len(rows),"rows of data scraped and saved to",filename)

def event_name(name):
    return event.partition("/")[2].replace("-metres","m").replace("-kilometres","km")

if __name__ == "__main__":
    url = "https://worldathletics.org/records/toplists/sprints/100-metres/all/women/senior/2025"
    filename = os.path.dirname(__file__)+"\\toplists.csv"
    #scrape_tables(url, filename)

    for year in range(2001,2025):
        for gender in ["men", "women"]:
            for event in [
                #"sprints/100-metres",
                #"middlelong/800-metres",
                #"middlelong/1500-metres",
                #"middlelong/5000-metres",
                "road-running/10-kilometres"#,
                #"road-running/marathon"
                ]:
                url = (f"https://worldathletics.org/records/toplists/{event}/all/{gender}/senior/{year}")
                filename = (f"{os.path.dirname(__file__)}\\Datafiles\\{gender}-{event_name(event)}-{year}-toplist.csv")
                #print(filename)
                scrape_tables(url, filename)

    