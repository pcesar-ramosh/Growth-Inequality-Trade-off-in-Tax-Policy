"""
Variacion equivalente en consumo (CEV) aproximada a partir de los perfiles
promedio de ciclo de vida por tipo de habilidad.

Uso:  python cev_bienestar.py   (ejecutar dentro de la carpeta scripts/)

Archivos de entrada (carpeta ../resultados_benchmark):
  nu.txt                        masa de cada cohorte (Nu)
  lifecycletype_baseline.txt    escenario base
  lifecycletype_sim1.txt        tau_l - 3 p.p.
  lifecycletype_sim2.txt        tau_l + 3 p.p.
  lifecycletype_sim1c.txt       tau_c - 3 p.p.
  lifecycletype_sim2c.txt       tau_c + 3 p.p.
Columnas de lifecycletype: edad, activos (2 tipos), activos iniciales (2),
trabajo efectivo (2), horas (2), consumo (2). Tipo 1 = baja productividad.
"""
import numpy as np, os
d = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'resultados_benchmark')
beta, gamma, sigma, n = 0.99, 0.435, 2.0, 0.01
shares = np.array([0.30, 0.70])          # measty en DEMOGRAPHICS.F90
nu = np.loadtxt(os.path.join(d, 'nu.txt'))
S = nu * (1 + n) ** np.arange(len(nu))   # probabilidad de sobrevivir hasta cada edad
disc = beta ** np.arange(len(nu)) * S

def u(c, l):
    return ((c ** gamma * (1 - l) ** (1 - gamma)) ** (1 - sigma)) / (1 - sigma)

def W(f):
    x = np.loadtxt(os.path.join(d, f))
    return np.array([(disc * u(x[:, 9 + t], x[:, 7 + t])).sum() for t in range(2)])

wb = W('lifecycletype_baseline.txt')
print('Utilidad de por vida (base): baja %.2f  alta %.2f' % tuple(wb))
for f, lab in [('lifecycletype_sim1.txt', 'tau_l -3'), ('lifecycletype_sim2.txt', 'tau_l +3'),
               ('lifecycletype_sim1c.txt', 'tau_c -3'), ('lifecycletype_sim2c.txt', 'tau_c +3')]:
    ws = W(f)
    g = (ws / wb) ** (1 / (gamma * (1 - sigma))) - 1
    gt = ((shares @ ws) / (shares @ wb)) ** (1 / (gamma * (1 - sigma))) - 1
    print('%-9s CEV (%%): baja %6.2f  alta %6.2f  promedio %6.2f' % (lab, 100 * g[0], 100 * g[1], 100 * gt))
