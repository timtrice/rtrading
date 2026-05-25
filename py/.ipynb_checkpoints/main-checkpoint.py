from urllib.request import urlopen
from dotenv import load_dotenv
from itertools import chain

import asyncio
import atexit
import csv
import datetime
import dateutil
import json
import numpy as np
import os
import pandas as pd
import sys
import tda

import get_watchlists as watchlists
import get_instruments as instruments
import get_ohlc as ohlc

input = {
  "symbols": ["AAPL", "AMD", "NVDA"],
  "market": "SPY", 
  "start_datetime": "1970-01-01",
  "end_datetime": datetime.datetime.today(),
  "frequency": "D1",
  "atr_n": 10,
  "vsma_n": 10,
  "ema_fast_n": 9,
  "ema_slow_n": 21, 
  "trs_fast_n": 9, 
  "trs_slow_n": 21, 
  "trv_fast_n": 9, 
  "trv_slow_n": 21
}

load_dotenv()

def make_webdriver():

    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver

# Create a new client
client = tda.auth.easy_client(
    os.environ.get("API_KEY"),
    os.environ.get("REDIRECT_URI"),
    '/home/timtrice/Projects/trading/token.json',
    make_webdriver, asyncio=True)

if __name__ == '__main__':
  watchlists = asyncio.run(
    watchlists.get_watchlists(os.environ.get("TDA_IND_ACCOUNT")))
