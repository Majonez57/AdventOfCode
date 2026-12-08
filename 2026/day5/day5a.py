import sys
sys.setrecursionlimit(20000)


with open('input.txt', 'r') as f:
    buttons = f.read().splitlines()[0]

buttons = buttons.split(' ')

def press_button(value, button):

    if button == '[oct]':
        return int(oct(value)[2:])
    if button == '[bksp]':
        if value < 10: return 0 # single digit
        return int(str(value)[:-1])
    if '->' in button:
        a = button[1]
        b = button[-2]

        return int(str(value).replace(a, b))
    if '*' in button:
        return value * int(button[2])
    if '/' in button:
        return value // int(button[2])
    else:
        return int(str(value) + button[1])

global COUNT 
COUNT = 0
DEPTH = 3
value = 0

# print(press_button(0, '[9]'))
# print(press_button(9, '[oct]'))

def recurse(value, d, reachable, bs):   
    if False: 
        return sum
    else:
        for button in buttons:
            blist = bs + [button]
            newval = press_button(value, button)
            if newval > 9999: 
                newval = value
            
            if newval not in reachable: # number not already reached (pruning)
                #print(newval, blist)
                reachable.add(newval)
                recurse(newval, d+1, reachable, blist)
        
        return reachable

nums = recurse(0, 0, set(), [])

print(sum(list(nums)))
