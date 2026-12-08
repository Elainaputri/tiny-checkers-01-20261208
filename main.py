import http.client
import json
import os
import random
from urllib.parse import urlsplit

SQUARES = tuple('abcdefgh'[2*(i%4)+(i//4)%2]+str(i//4+1) for i in range(32))
STEPS, JUMPS = [], []
for directions in (((1,-1),(1,1)),((-1,-1),(-1,1)),((1,-1),(1,1),(-1,-1),(-1,1))):
    steps, jumps = [], []
    for square in range(32):
        row, col = square//4, 2*(square%4)+(square//4)%2
        near, far = [], []
        for dr, dc in directions:
            r, c = row+dr, col+dc
            if 0<=r<8 and 0<=c<8:
                middle = r*4+c//2
                near.append(middle)
                r, c = row+2*dr, col+2*dc
                if 0<=r<8 and 0<=c<8:
                    far.append((middle,r*4+c//2))
        steps.append(tuple(near))
        jumps.append(tuple(far))
    STEPS.append(steps)
    JUMPS.append(jumps)

def generate(black, white, kings, side):
    own, enemy = (black,white) if side==0 else (white,black)
    captures = []
    def save(path, us, them, crowned, capture):
        b,w = (us,them) if side==0 else (them,us)
        captures.append((path,b,w,crowned,capture))
    def jump(square, us, them, crowned, path):
        origin = 1<<square
        king = bool(crowned&origin)
        continued = False
        for middle, target in JUMPS[2 if king else side][square]:
            victim, landing = 1<<middle, 1<<target
            if them&victim and not (us|them)&landing:
                continued = True
                u, v = us^origin|landing, them^victim
                promotes = not king and target//4==(7 if side==0 else 0)
                k = crowned&~(origin|victim)
                if king or promotes:
                    k |= landing
                if promotes:
                    save(path+(target,),u,v,k,True)
                else:
                    jump(target,u,v,k,path+(target,))
        if not continued and len(path)>1:
            save(path,us,them,crowned,True)
    pieces = own
    while pieces:
        bit = pieces&-pieces
        pieces ^= bit
        square = bit.bit_length()-1
        jump(square,own,enemy,kings,(square,))
    if captures:
        return captures
    pieces = own
    while pieces:
        bit = pieces&-pieces
        pieces ^= bit
        square = bit.bit_length()-1
        king = bool(kings&bit)
        for target in STEPS[2 if king else side][square]:
            landing = 1<<target
            if not (own|enemy)&landing:
                k = kings&~bit
                if king or target//4==(7 if side==0 else 0):
                    k |= landing
                save((square,target),own^bit|landing,enemy,k,False)
    return captures

def evaluate(black, white, kings, side):
    value = 100*(black.bit_count()-white.bit_count())
    value += 60*((black&kings).bit_count()-(white&kings).bit_count())
    return value if side==0 else -value

class Budget(Exception):
    pass

remaining = 0
table = {}
killers = {}
randomizer = random.Random(0)
ZOBRIST = tuple(tuple(randomizer.getrandbits(64) for _ in range(32)) for _ in range(4))
SIDE_KEY = randomizer.getrandbits(64)

def zobrist(black, white, kings, side):
    key = SIDE_KEY if side else 0
    for kind,pieces in enumerate((black&~kings,black&kings,white&~kings,white&kings)):
        while pieces:
            bit = pieces&-pieces
            pieces ^= bit
            key ^= ZOBRIST[kind][bit.bit_length()-1]
    return key

def search(black, white, kings, side, quiet, plies, depth, alpha, beta):
    global remaining
    remaining -= 1
    if remaining<0:
        raise Budget
    if quiet>=40:
        return 0
    entry = None
    if depth>0:
        state = (black,white,kings,side,quiet,plies)
        key = (zobrist(black,white,kings,side),quiet,plies)
        entry = table.get(key)
        if entry is not None and entry[0]==state and entry[1]>=depth:
            score,flag = entry[2:4]
            if flag==0 or (flag==1 and score>=beta) or (flag==-1 and score<=alpha):
                return score
    moves = generate(black,white,kings,side)
    if not moves:
        return -30000+plies
    if plies>=400:
        return 0
    if depth<=0:
        return evaluate(black,white,kings,side)
    preferred = entry[4] if entry is not None and entry[0]==state else None
    killer_moves = killers.get(plies,())
    moves.sort(key=lambda move: (move[0]!=preferred,-len(move[0]) if move[4] else 0,move[0] not in killer_moves))
    original_alpha = alpha
    best, best_path = -40000, None
    for path,b,w,k,capture in moves:
        score = -search(b,w,k,1-side,0 if capture else quiet+1,plies+1,depth-1,-beta,-alpha)
        if score>best:
            best,best_path = score,path
        alpha = max(alpha,score)
        if alpha>=beta:
            if not capture and path not in killer_moves:
                killers[plies] = (path,)+tuple(killer_moves[:1])
            break
    flag = -1 if best<=original_alpha else 1 if best>=beta else 0
    table[key] = (state,depth,best,flag,best_path)
    return best

def choose(game):
    global remaining
    if len(game['legal_moves'])==1:
        return game['legal_moves'][0]
    board,colour,quiet = game['position'].split()
    black = white = kings = 0
    for i,piece in enumerate(board):
        if piece.lower()=='b': black |= 1<<i
        if piece.lower()=='w': white |= 1<<i
        if piece in 'BW': kings |= 1<<i
    side = int(colour=='w')
    selected = game['legal_moves'][0]
    moves = generate(black,white,kings,side)
    table.clear()
    killers.clear()
    remaining = 6000
    for depth in range(1,41):
        moves.sort(key=lambda move: ''.join(SQUARES[i] for i in move[0])!=selected)
        best, candidate = -40000, selected
        try:
            for path,b,w,k,capture in moves:
                move = ''.join(SQUARES[i] for i in path)
                assert move in game['legal_moves'], move
                value = -search(b,w,k,1-side,0 if capture else int(quiet)+1,game['plies']+1,depth-1,-40000,-best)
                if value>best:
                    best,candidate = value,move
        except Budget:
            break
        selected = candidate
        if abs(best)>29000:
            break
    return selected

def run():
    url = urlsplit(os.environ['MAKEFUN_ENV_URL'])
    connection = http.client.HTTPConnection(url.hostname,url.port)
    def post(route,body):
        connection.request('POST',url.path+route,json.dumps(body),{'Content-Type':'application/json'})
        response = connection.getresponse()
        answer = json.loads(response.read())
        if response.status!=200:
            raise RuntimeError(answer)
        return answer
    while True:
        game = post('/game',{})
        if game['status']=='done':
            break
        while game['status']=='your_move':
            game = post('/move',{'game':game['game'],'move':choose(game)})
        print(game['game'],game['outcome'],game['reason'],flush=True)

if __name__=='__main__':
    run()
