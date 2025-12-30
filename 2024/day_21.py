from functools import cache
from itertools import combinations, chain
import math
from operator import concat

example = '''\
029A
980A
179A
456A
379A
'''

# example = '''\
# 0
# '''

# <vA <A A >>^A vA A <^A >A
# v<<A >>^A
# < A
# 0

# input = example.splitlines()

with open('inputs/day_21.txt', 'r') as input_file:
    input = input_file.read().splitlines()

# 789
# 456
# 123
# .0A
numeric_pad = {
    '7': {'A': '7', 'v': '4', '>': '8'},
    '8': {'A': '8', 'v': '5', '<': '7', '>': '9'},
    '9': {'A': '9', 'v': '6', '<': '8'},
    '4': {'A': '4', 'v': '1', '>': '5', '^': '7'},
    '5': {'A': '5', 'v': '2', '<': '4', '>': '6', '^': '8'},
    '6': {'A': '6', 'v': '3', '<': '5', '^': '9'},
    '1': {'A': '1', '>': '2', '^': '4'},
    '2': {'A': '2', 'v': '0', '<': '1', '>': '3', '^': '5'},
    '3': {'A': '3', 'v': 'A', '<': '2', '^': '6'},
    '0': {'A': '0', '^': '2', '>': 'A'},
    'A': {'A': 'A', '<': '0', '^': '3'},
}

# .^A
# <v>
direction_pad = {
    '^': {'A': '^', 'v': 'v', '>': 'A'},
    'A': {'A': 'A', 'v': '>', '<': '^'},
    '<': {'A': '<', '>': 'v'},
    'v': {'A': 'v', '<': '<', '>': '>', '^': '^'},
    '>': {'A': '>', '<': 'v', '^': 'A'},
}

# In summary, there are the following keypads:
    # One directional keypad that you are using.
    # Two directional keypads that robots are using.
    # One numeric keypad (on a door) that a robot is using.


def neighbor_states(current_node):
    current_a_button, current_b_button, current_button = current_node
    for new_human_button, new_current_a_button in direction_pad[current_a_button].items():
        new_current_b_button = current_b_button
        new_current_button = current_button

        if new_human_button == 'A':
            if new_current_a_button not in direction_pad[new_current_b_button].keys():
                continue
            new_current_b_button = direction_pad[new_current_b_button][new_current_a_button]

            if new_current_a_button == 'A':
                if new_current_b_button not in numeric_pad[new_current_button].keys():
                    continue
                new_current_button = numeric_pad[new_current_button][new_current_b_button]
            
        new_node = (new_current_a_button, new_current_b_button, new_current_button)
        yield (new_human_button, new_node)

def reconstruct_path(seen, current_node) -> list[str]:
    current_human_button, current_state = current_node
    
    path = ['A']
    path.append(current_human_button)
    
    while current_state:
        parent_human_button, parent_state = seen[current_state]
        path.append(parent_human_button) if parent_human_button else None
        current_state = parent_state
    return list(reversed(path))

def shortest_path(current_button: str, target_button: str) -> list[str]:
    # print(f'shortest_path {current_button} -> {target_button}')
    current_state = ('A', 'A', current_button)
    
    queue = [(None, current_state)]
    seen = { current_state: (None, None) }
    
    while queue:
        current_node = queue.pop(0)
        current_human_button, current_state = current_node

        # parent_state = seen[current_state][1]
        # print(f'v1 {parent_state} -> {current_human_button} -> {current_state}')
        
        if current_state == ('A', 'A', target_button):
            return reconstruct_path(seen, current_node)

        for neighbor_human_button, neighbor_state in neighbor_states(current_state):                
            if neighbor_state not in seen:
                seen[neighbor_state] = (current_human_button, current_state)
                queue.append((neighbor_human_button, neighbor_state))

    raise ValueError(f'No path found from {current_button} to {target_button}')

complexities = []
for code in input:
    current_button = 'A'
    sequences = []
    
    for code_char in code:
        sequences.append(shortest_path(current_button, code_char))
        current_button = code_char

    numeric = int(code[:-1])
    # numeric = 0
    sequence_length = len(list(chain.from_iterable(sequences)))
    complexity = numeric * sequence_length

    # print(sequences)

    # print(f'{sequence_length} * {numeric} = {complexity}')
    complexities.append(complexity)

# pt1:
print(sum(complexities)) # 203814