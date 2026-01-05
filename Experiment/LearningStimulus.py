from psychopy import visual
from copy import copy


class LearningStimulusSingle(object):
    """ Draws a single stimulus """

    def __init__(self, win, stimulus, color, stimulus_type, x_pos, **kwargs):
        self.win = win
        self.x_pos = x_pos
        self.x_pos_current = x_pos
        self.stimulus_type = stimulus_type
        self.stimulus = None
        if self.stimulus_type == 'colors':
            _ = kwargs.pop('text_height')
            self.stimulus = visual.Rect(self.win, fillColor=stimulus, pos=(x_pos, 0), **kwargs)

        elif self.stimulus_type == 'grid':
            kws = copy(kwargs)
            _ = kws.pop('height')
            _ = kws.pop('width')
            x_mean = x_pos
            y_mean = 0
            n_rows = 4
            n_cols = n_rows
            size = kws.pop('text_height') * 1.2 / n_rows
            total_x = size * n_cols
            total_y = size * n_rows
            x_pos_min = x_mean - total_x / 2 - size / 2
            y_pos_min = y_mean - total_y / 2 - size / 2
            target = tuple(stimulus.split(","))
            self.stimulus = []
            x = x_pos_min
            for i in range(n_rows):
                y = y_pos_min
                x += size
                for j in range(n_cols):
                    y += size
                    if i is int(target[0]) and j is int(target[1]):
                        self.stimulus.append(visual.Rect(win, width=size, height=size,
                                                         lineColor=tuple(color.split(",")), pos=(x, y), lineWidth=4,
                                                         lineColorSpace='rgb255', fillColor=tuple(color.split(",")),
                                                         fillColorSpace = 'rgb255'))
                    else:
                        self.stimulus.append(visual.Rect(win, width=size, height=size, lineColorSpace='rgb255',
                                                         lineColor=tuple(color.split(",")), pos=(x, y), lineWidth=4))

        elif self.stimulus_type == 'symbol':
            kws = copy(kwargs)
            _ = kws.pop('height')
            _ = kws.pop('width')
            height = kws.pop('text_height')

            if stimulus in ['Z', 'z', 'q'] and kws['font'] == 'Agathodaimon':
                # These three symbols are too high/wide, decrease size
                height -= 1.3
            if kws['font'] == 'Glagolitsa':
                # This font is slightly "larger" than Agathodaimon, decrease size
                height *= 0.8

            self.stimulus = visual.TextStim(self.win,
                                            text=stimulus,
                                            height=height,
                                            alignHoriz='center',
                                            alignVert='center',
                                            pos=(x_pos, 0),
                                            **kws)
            self.stimulus.colorSpace = 'rgb255'
            self.stimulus.color = tuple(color.split(","))

    def draw(self):
        if self.stimulus_type == 'grid':
            for k in range(len(self.stimulus)):
                self.stimulus[k].draw()
        else:
            self.stimulus.draw()

class ImageTrial(object):
    def __init__(self, win, colors, text_height, square_height, y_pos = 0):
        self.win = win
        x_pos_text = -2*square_height
        self.stimuli = []
        for val in ['20', '40', '60', '80', '100']:
            text_stim = visual.TextStim(self.win,
                                    text=val,
                                    height=text_height,
                                    pos=(x_pos_text, y_pos-square_height))
            x_pos_text += square_height
            self.stimuli.append(text_stim)

        x_pos_stim = -2*square_height
        print(colors)
        for color in colors:
            print(color)
            square_stim = visual.Rect(self.win,
                                    width=square_height,
                                    height=square_height,
                                    lineColorSpace='rgb255',
                                    fillColor=tuple(color.split(",")),
                                    fillColorSpace='rgb255',
                                    lineColor=tuple(color.split(",")),
                                    pos=(x_pos_stim, y_pos))
            square_stim.colorSpace = 'rgb255'
            x_pos_stim += square_height
            self.stimuli.append(square_stim)

    def draw(self):
        for k in range(len(self.stimuli)):
            self.stimuli[k].draw()

class SelectionRectangle(object):

    def __init__(self, win, x_pos, **kwargs):
        self.win = win
        rect_line_width = kwargs['rect_line_width']
        kwargs.pop('rect_line_width')
        height = kwargs['height']
        width = kwargs['width']
        kwargs.pop('height')
        kwargs.pop('width')
        kwargs.pop('text_height')

        self.selection_rect = visual.Rect(self.win,
                                          width=width+.5,
                                          height=height+.5, fillColor=None,
                                          pos=(x_pos, 0),
                                          lineWidth=rect_line_width,
                                          **kwargs)

    def draw(self):
        self.selection_rect.draw()

class FixationCross(object):
    """
    Fixation cross built according to recommendations in the following paper:

    Thaler, L., Schutz, A.C., Goodale, M.A., & Gegenfurtner, K.R. (2013). What is the best fixation target? The
    effect of target shape on stability of fixational eye movements. Vision research (2016), 76, 31-42.

    This small fixation cross combining a cross, bulls eye, and circle, apparently minimizes micro-saccadic movements
    during fixation.

    Parameters
    -----------
    win : psychopy.visual.Window instance
    outer_radius : float
        Radius of outer circle, in degrees of visual angle. Defaults to 0.15
    inner_radius : float
        Radius of inner circle (bulls eye), in degrees of visual angle. Defaults to 0.3
    bg : tuple
        RGB of background color. Defaults to (0.5, 0.5, 0.5) - gray screen.
    """

    def __init__(self, win, outer_radius=.3, inner_radius=.15, bg=(0.5, 0.5, 0.5)):

        self.fixation_circle = visual.Circle(win,
                                             radius=outer_radius,
                                             units='deg', fillColor='black', lineColor=bg)
        self.fixation_vertical_bar = visual.Rect(win, width=inner_radius, height=outer_radius * 2,
                                                 units='deg', fillColor=bg,
                                                 lineColor=bg)
        self.fixation_horizontal_bar = visual.Rect(win, width=outer_radius * 2, height=inner_radius,
                                                   units='deg', fillColor=bg,
                                                   lineColor=bg)
        self.fixation_bulls = visual.Circle(win, radius=inner_radius/2,
                                            units='deg', fillColor='black',
                                            lineColor='black')

    def draw(self):
        """
        Draws the fixation cross
        """

        self.fixation_circle.draw()
        self.fixation_vertical_bar.draw()
        self.fixation_horizontal_bar.draw()
        self.fixation_bulls.draw()

class BlankITI(object):

    def __init__(self, win, fillColor = 'black'):
        self.blank_stim = visual.Rect(win, width=5, height=5,
                                                 units='deg', fillColor=fillColor,
                                      lineColor = fillColor)

    def draw(self):
        """
        Draws the blank screen
        """
        self.blank_stim.draw()


#
# class LearningStimulus(object):
#     """ ToDo: document something about the chosen stimuli. Japanese signs, a la Michael Frank? Or colors?
#     Agathodaimon alphabet seems to work
#     """
#
#     def __init__(self, win, set, stimulus_type='colors', x_pos=(-1, 1), **kwargs):
#         self.win = win
#         self.x_pos = x_pos
#         self.x_pos_current = x_pos
#         self.selected = None
#
#         if 'rect_line_width' in kwargs.keys():
#             rect_line_width = kwargs['rect_line_width']
#             kwargs.pop('rect_line_width')
#
#         if stimulus_type == 'colors':
#             kwargs.pop('text_height')
#             self.stimuli = [
#                 visual.Rect(self.win, fillColor=set[0], pos=(x_pos[0], 0), **kwargs),
#                 visual.Rect(self.win, fillColor=set[1], pos=(x_pos[1], 0), **kwargs)
#             ]
#         elif stimulus_type == 'agathodaimon':
#             kws = copy(kwargs)
#             kws.pop('height')
#             kws.pop('width')
#             height = kws['text_height']
#             kws.pop('text_height')
#             self.stimuli = [
#                 visual.TextStim(self.win, text=set[0], height=height, pos=(0, 0),  #pos=(x_pos[0], 0),
#                                 font='Agathodaimon',
#                                 fontFiles=['./lib/AGATHODA.TTF'], **kws),
#                 visual.TextStim(self.win, text=set[1], height=height, pos=(0, 0),
#                                 font='Agathodaimon',
#                                 fontFiles=['./lib/AGATHODA.TTF'], **kws)
#             ]
#
#         height = kwargs['height']
#         width = kwargs['width']
#         kwargs.pop('height')
#         kwargs.pop('width')
#         kwargs.pop('text_height')
#
#         self.selection_rect = [
#             visual.Rect(self.win, width=width+.5, height=height+.5, fillColor=None,
#                         pos=(x_pos[0], 0), lineWidth=rect_line_width, **kwargs),
#             visual.Rect(self.win, width=width+.5, height=height+.5, fillColor=None,
#                         pos=(x_pos[1], 0), lineWidth=rect_line_width, **kwargs)
#         ]
#
#     def reverse_order(self):
#         """
#         on half of all trials, we want to 'reverse' the presentation order of the stimuli to prevent any left/right
#         biases
#         """
#
#         self.x_pos_corrent = self.x_pos[1], self.x_pos[0]
#
#         for i in range(len(self.stimuli)):
#             self.stimuli[i].pos = self.x_pos_current[i]
#
#     def draw(self):
#         for stim in self.stimuli:
#             stim.draw()
#
#     def draw_selection_rect(self):
#
#         if self.selected is not None:
#             self.selection_rect[self.selected].draw()
