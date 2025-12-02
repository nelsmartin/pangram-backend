import matplotlib.pyplot as plt

def count_char_occurances(sentence, target_char):
    count = 0
    for char in sentence.lower(): 
        if char == target_char:
            count += 1
    return count

int_to_word = {
    0: "zero",
    1: "one",
    2: "twos",
    3: "threes",
    4: "fours",
    5: "fives",
    6: "sixs",
    7: "sevens",
    8: "eights",
    9: "nines",
    10: "tens",
    11: "elevens",
    12: "twelves",
    13: "thirteens",
    14: "fourteens",
    15: "fifteens",
    16: "sixteens",
    17: "seventeens",
    18: "eighteens",
    19: "nineteens",
    20: "twentys",
    21: "twenty-ones",
    22: "twenty-twos",
    23: "twenty-threes",
    24: "twenty-fours",
    25: "twenty-fives",
    26: "twenty-sixs",
    27: "twenty-sevens",
    28: "twenty-eights",
    29: "twenty-nines",
    30: "thirtys",
    31: "thirty-ones",
    32: "thirty-twos",
    33: "thirty-threes",
    34: "thirty-fours",
    35: "thirty-fives",
    36: "thirty-sixs",
    37: "thirty-sevens",
    38: "thirty-eights",
    39: "thirty-nines",
    40: "fortys",
    41: "forty-ones",
    42: "forty-twos",
    43: "forty-threes",
    44: "forty-fours",
    45: "forty-fives",
    46: "forty-sixs",
}

char_counts = {
    'a': 0,
    'b': 0,
    'c': 0,
    'd': 0,
    'e': 0,
    'f': 0,
    'g': 0,
    'h': 0,
    'i': 0,
    'j': 0,
    'k': 0,
    'l': 0,
    'm': 0,
    'n': 0,
    'o': 0,
    'p': 0,
    'q': 0,
    'r': 0,
    's': 0,
    't': 0,
    'u': 0,
    'v': 0,
    'w': 0,
    'x': 0,
    'y': 0,
    'z': 0
}
good_char_counts = {
    'a': 4,
    'b': 1,
    'c': 2,
    'd': 1,
    'e': 30,
    'f': 6,
    'g': 5,
    'h': 7,
    'i': 11,
    'j': 1,
    'k': 1,
    'l': 2,
    'm': 2,
    'n': 18,
    'o': 15,
    'p': 2,
    'q': 1,
    'r': 5,
    's': 27,
    't': 18,
    'u': 2,
    'v': 7,
    'w': 8,
    'x': 2,
    'y': 3,
    'z': 1

}

all_five_char_counts = {
    'a': 5,
    'b': 5,
    'c': 5,
    'd': 5,
    'e': 5,
    'f': 5,
    'g': 5,
    'h': 5,
    'i': 5,
    'j': 5,
    'k': 5,
    'l': 5,
    'm': 5,
    'n': 5,
    'o': 5,
    'p': 5,
    'q': 5,
    'r': 5,
    's': 5,
    't': 5,
    'u': 5,
    'v': 5,
    'w': 5,
    'x': 5,
    'y': 5,
    'z': 5
}
def create_sentence(seed, counts):
    sentence = seed
    for char in counts:
        sentence += (int_to_word[counts[char]])
    return sentence


def update_counts(sentence, char_counts):
    new_counts = {}
    for char in char_counts:
        update = count_char_occurances(sentence, char)
        new_counts[char] = update
    return new_counts
    
seed = "this pangram contains abcdefghijklmnopqrstuvwxyz" 

sentence = create_sentence(seed, all_five_char_counts)
counts = update_counts(sentence, all_five_char_counts)
print(counts)
num_Es = []
for i in range(1000):
    new_sentence = create_sentence(seed, counts)
    sentence = new_sentence
    new_counts = update_counts(sentence, counts)
    num_Es.append(new_counts['e'])
    counts = new_counts

print(num_Es)
print("Max Es:", max(num_Es))
test_sentence = "Hi fam, this sentence has four as, one b, two cs, two ds, twenty-nine es, eight fs, two gs, five hs, nine is, one j, one k, two ls, two ms, twenty-two ns, seventeen os, one p, one q, four rs, twenty-five ss, twenty ts, four us, seven vs, twelve ws, one x, five ys, and one z."
test_counts = update_counts(test_sentence, char_counts)
print(test_counts)