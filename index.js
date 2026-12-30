import { Elm } from "./src/Main.elm";
import cardBackUrl from 'url:./static/card-backs.svg';
import cardFrontUrl from 'url:./static/card-fronts.svg';

console.log(cardBackUrl);
console.log(cardFrontUrl);

Elm.Main.init({ node: document.getElementById('root') });